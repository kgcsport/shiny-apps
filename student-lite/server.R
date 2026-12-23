#!/usr/bin/env Rscript
# Student Lite: a small HTTP service that gives students a fast page for the
# two things they do most in Class Job Market, checking their points and
# entering wage bids, without opening a Shiny session.
#
# It is a demo, not a replacement. It runs beside the Shiny app against the
# same SQLite database and loads the Shiny app's own code, so the rules that
# decide whether bidding is open, which jobs can be bid on, and how a password
# is checked are the app's functions, not a second copy of them.
#
# Run:  Rscript student-lite/server.R        (LITE_PORT, default 8090)
# The database is found the same way the Shiny app finds it
# (CONNECT_CONTENT_DIR or /srv/shiny-server/appdata).

suppressPackageStartupMessages({ library(httpuv); library(jsonlite) })

lite_dir <- local({
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
  configured <- Sys.getenv("LITE_DIR", "")
  if (nzchar(configured)) configured
  else if (length(file_arg)) dirname(normalizePath(file_arg[1]))
  else if (dir.exists("student-lite")) normalizePath("student-lite")
  else getwd()
})

lite_hub_path <- function() {
  candidates <- c(Sys.getenv("LITE_HUB_APP", ""),
                  file.path(lite_dir, "..", "apps", "class-job-market", "app.R"),
                  "/srv/shiny-server/class-job-market/app.R")
  hit <- candidates[nzchar(candidates) & file.exists(candidates)]
  if (!length(hit)) stop("Cannot find the Class Job Market app.R; set LITE_HUB_APP.")
  normalizePath(hit[1])
}

# Load the hub's code once. `hub` then holds its database helpers and rules.
lite_load_hub <- function(path = lite_hub_path()) {
  hub <- new.env(parent = globalenv())
  source(path, local = hub, chdir = TRUE)
  risk_dir <- file.path(dirname(path), "..", "club-insurance-game")
  risk <- new.env(parent = globalenv())
  sys.source(file.path(risk_dir, "risk_math.R"), envir = risk)
  sys.source(file.path(risk_dir, "student_play.R"), envir = risk)
  risk$risk_insurance_schema(function(sql) DBI::dbExecute(hub$main_con(), sql))
  hub$lite_risk <- risk
  hub
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

lite_json <- function(body, status = 200L, headers = list()) list(
  status = as.integer(status),
  headers = c(list("Content-Type" = "application/json; charset=utf-8",
                   "Cache-Control" = "no-store"), headers),
  body = jsonlite::toJSON(body, auto_unbox = TRUE, null = "null", na = "null", digits = NA))

lite_new_app <- function(hub, secure_cookie = FALSE) {
  q <- hub$db_query
  # Sessions are the hub's own. After Google sign-in the hub's login relay
  # stores a token in arcade_sessions and sets it as the arcade_token cookie for
  # the whole site; this service accepts that same cookie, so a student who is
  # signed in to the Shiny app is signed in here, and the reverse. A password
  # login issues the same kind of token.
  session_seconds <- as.integer(hub$SESSION_DAYS %||% 14L) * 86400L
  token_cookie <- function(token) paste0(
    "arcade_token=", utils::URLencode(token, reserved = TRUE), "; Path=/; SameSite=Lax; Max-Age=", session_seconds,
    if (secure_cookie) "; Secure" else "")
  clear_cookie <- "arcade_token=; Path=/; SameSite=Lax; Max-Age=0"
  session_token <- function(req) {
    cookies <- strsplit(req$HTTP_COOKIE %||% "", ";\\s*")[[1]]
    value <- sub("^arcade_token=", "", cookies[startsWith(cookies, "arcade_token=")])
    if (!length(value)) return("")
    token <- utils::URLdecode(value[1])
    if (grepl("^[A-Za-z0-9]{20,128}$", token, perl = TRUE)) token else ""
  }
  session_user <- function(req) {
    row <- hub$lookup_token(session_token(req))
    if (!nrow(row)) return(NULL)
    if (as.integer(row$active[1] %||% 1L) == 0L || as.integer(row$is_admin[1] %||% 0L) == 1L ||
        as.integer(row$is_demo[1] %||% 0L) == 1L) return(NULL)
    row[1, c("user_id", "display_name", "course", "section"), drop = FALSE]
  }
  # For the once-a-second change check only: a session found in the database
  # is remembered for 30 seconds, so the check does not look it up each time.
  # It answers with a counter and nothing else.
  seen_sessions <- new.env()
  signed_in_lately <- function(token, now = as.numeric(Sys.time())) {
    if (!nzchar(token)) return(FALSE)
    until <- seen_sessions[[token]]
    if (!is.null(until) && until > now) return(TRUE)
    if (!nrow(hub$lookup_token(token))) return(FALSE)
    if (length(seen_sessions) > 5000L) rm(list = ls(seen_sessions), envir = seen_sessions)
    seen_sessions[[token]] <- now + 30
    TRUE
  }
  read_body <- function(req) {
    raw <- tryCatch(req$rook.input$read(), error = function(e) raw(0))
    if (length(raw) > 20000L) return(NULL)
    tryCatch(jsonlite::fromJSON(rawToChar(raw), simplifyVector = FALSE), error = function(e) NULL)
  }

  # The student's course/section scope and the class date that scope has
  # selected, resolved the same way the hub resolves them for a student.
  scope_key <- function(user) {
    mapped <- q("SELECT scope_key FROM section_scope_memberships WHERE course_key=? AND section_key=? LIMIT 1;",
                list(hub$norm_key(user$course), hub$norm_key(user$section)))
    if (nrow(mapped) && nzchar(mapped$scope_key[1] %||% "")) mapped$scope_key[1]
    else hub$section_scope_key(user$course, user$section)
  }
  # Settings are read for the student's own section, then course, then
  # app-wide, exactly as the hub reads them for that student.
  setting_context <- function(user) list(course = hub$norm_key(user$course), sections = hub$norm_key(user$section),
                                         scope = scope_key(user), level = "auto")
  scoped_setting <- function(key, scope, default) hub$resolve_setting(key, default, with_scope = TRUE)$value
  round_row <- function(scope) {
    mapped <- q("SELECT sar.round_id FROM scope_active_rounds sar JOIN weekly_rounds wr ON wr.id=sar.round_id
                 WHERE sar.scope_key=? LIMIT 1;", list(scope))
    rid <- if (nrow(mapped)) as.integer(mapped$round_id[1]) else hub$active_round_id()
    if (is.na(rid)) return(data.frame())
    # A section with no selected date falls back to the app-wide date, but
    # never to a date that belongs to a different course/section.
    owners <- q("SELECT scope_key FROM scope_rounds WHERE round_id=?;", list(rid))$scope_key
    if (!nrow(mapped) && length(owners) && !scope %in% owners) return(data.frame())
    q("SELECT * FROM weekly_rounds WHERE id=?;", list(rid))
  }
  # Jobs a student bids on: every active post for the date except volunteer
  # jobs, which inherit the cold-call wage. Same query and filter as the hub.
  wage_posts <- function(rid) {
    posts <- q("SELECT jp.id AS job_post_id, jp.job_name, jp.category_id,
                       COALESCE(jp.wage_override, jc.default_wage, 0) AS default_wage,
                       COALESCE(jp.description, jc.description, '') AS description,
                       COALESCE(NULLIF(jp.selection_time,''), NULLIF(jc.selection_time,''), 'any') AS selection_time,
                       jc.name AS category_name
                FROM job_posts jp LEFT JOIN job_categories jc ON jc.id=jp.category_id
                WHERE jp.round_id=? AND COALESCE(jp.active,1)=1
                ORDER BY jp.display_order, jp.job_name;", list(rid))
    if (!nrow(posts)) return(posts)
    volunteer <- tolower(trimws(as.character(posts$category_name %||% ""))) == "volunteer" |
      tolower(trimws(as.character(posts$selection_time %||% ""))) == "volunteer" |
      grepl("^volunteer", tolower(as.character(posts$job_name %||% "")))
    posts[!volunteer, , drop = FALSE]
  }
  bidding_status <- function(round) {
    if (!nrow(round)) return(list(open = FALSE, message = "No class date is selected yet."))
    if (!identical(as.character(round$assignment_mode[1] %||% "random"), "wage_bidding"))
      return(list(open = FALSE, message = "This class date is not accepting wage bids."))
    window <- hub$round_bid_window_status(round[1, ], tz = hub$get_setting("class_tz", "America/New_York"))
    lock <- hub$bid_lock_status()
    if (isTRUE(window$scheduled) && isTRUE(lock$locked)) return(list(open = FALSE, message = lock$locked_msg))
    if (!isTRUE(window$open)) return(list(open = FALSE, message = "The wage-bidding window is closed."))
    list(open = TRUE, message = "Bidding is open. Your last saved bids are used when bidding locks.")
  }
  state <- function(user) {
    scope <- scope_key(user)
    round <- round_row(scope)
    rid <- if (nrow(round)) as.integer(round$id[1]) else NA_integer_
    posts <- if (!is.na(rid) && identical(as.character(round$assignment_mode[1] %||% ""), "wage_bidding"))
      wage_posts(rid) else data.frame()
    mine <- if (!is.na(rid)) q(
      "SELECT jp.id AS job_post_id, COALESCE(jwb.min_wage, wb.min_wage) AS min_wage
       FROM job_posts jp
       LEFT JOIN job_wage_bids jwb ON jwb.round_id=jp.round_id AND jwb.job_post_id=jp.id AND jwb.user_id=?
       LEFT JOIN wage_bids wb ON wb.round_id=jp.round_id AND wb.category_id=jp.category_id AND wb.user_id=?
       WHERE jp.round_id=?;", list(user$user_id, user$user_id, rid)) else data.frame()
    no_anchor <- identical(as.character(scoped_setting("bid_no_anchor", scope, "0")), "1")
    # Points earned and held in this course only.
    wallet <- q(paste0("SELECT COALESCE(SUM(CASE WHEN earning=1 AND amount>0 THEN amount ELSE 0 END),0) earned,
                        COALESCE(SUM(amount),0) on_hand FROM token_ledger WHERE user_id=? AND ",
                       hub$row_course_sql("token_ledger"), "=?;"), list(user$user_id, hub$norm_key(user$course)))
    jobs <- lapply(seq_len(nrow(posts)), function(i) {
      post <- posts[i, ]
      bid <- mine$min_wage[mine$job_post_id == post$job_post_id]
      bid <- if (length(bid) && !is.na(bid[1])) as.numeric(bid[1]) else NULL
      list(job_post_id = as.integer(post$job_post_id), job_name = post$job_name,
           category = post$category_name %||% "", timing = post$selection_time %||% "any",
           description = post$description %||% "", my_bid = bid,
           # With the no-anchor switch on, the posted wage is never sent.
           posted_wage = if (no_anchor) NULL else as.numeric(post$default_wage))
    })
    # The student's own jobs for this class date. A job appears only once the
    # instructor has shown its group (start or end of class) to this section,
    # by the hub's own rule; until then only a count is sent.
    assigned <- if (!is.na(rid)) q(
      "SELECT jp.job_name, COALESCE(jp.description, '') AS description,
              ABS(COALESCE(ja.assigned_wage, jp.wage_override, jc.default_wage, 0)) AS wage,
              COALESCE(ja.outcome,'') AS outcome,
              COALESCE(NULLIF(NULLIF(ja.selection_time,''),'any'),
                       NULLIF(jp.selection_time,''), NULLIF(jc.selection_time,''), 'start') AS timing
       FROM job_assignments ja JOIN job_posts jp ON jp.id=ja.job_post_id
       LEFT JOIN job_categories jc ON jc.id=jp.category_id
       WHERE ja.round_id=? AND LOWER(ja.user_id)=LOWER(?) AND COALESCE(ja.status,'assigned')='assigned'
         AND COALESCE(ja.display_on_today,1)=1
       ORDER BY COALESCE(jp.display_order,99), jp.id;", list(rid, user$user_id)) else data.frame()
    reveals <- if (nrow(assigned)) q(
      "SELECT round_id, section, COALESCE(timing,'start') AS timing, COALESCE(revealed,0) AS revealed
       FROM assignment_timing_reveals WHERE round_id=?;", list(rid)) else data.frame()
    visible <- vapply(seq_len(nrow(assigned)), function(i)
      isTRUE(hub$assignment_is_revealed(user$section, assigned$timing[i], reveals, round_id = rid)), logical(1))
    practice <- nrow(round) > 0 && isTRUE(as.integer(round$practice_no_points[1] %||% 0L) == 1L)
    my_jobs <- lapply(which(visible), function(i) list(
      job_name = assigned$job_name[i], description = assigned$description[i],
      when = if (identical(hub$assignment_reveal_timing(assigned$timing[i]), "end")) "End of class" else "Start of class",
      # Practice dates pay nothing, so no wage is shown.
      wage = if (practice) NULL else as.numeric(assigned$wage[i]),
      outcome = if (nzchar(assigned$outcome[i])) assigned$outcome[i] else NULL))
    list(student = list(name = user$display_name, course = user$course, section = user$section),
         my_jobs = my_jobs, jobs_not_shown = sum(!visible),
         wallet = list(earned = as.numeric(wallet$earned[1]), on_hand = as.numeric(wallet$on_hand[1])),
         round = if (nrow(round)) list(label = round$label[1] %||% "", class_date = round$class_date[1] %||% "",
                                       # Which explanation of the wage the page should show.
                                       random_wage = identical(as.character(round$assignment_mode[1] %||% ""), "wage_bidding") &&
                                         identical(hub$normalize_wage_pricing_rule(round$wage_pricing_rule[1] %||% "pay_as_bid"), "random_wage"),
                                       practice = practice) else NULL,
         bidding = bidding_status(round), no_anchor = no_anchor, jobs = jobs)
  }
  # ── Account: grades, jobs and token history, read-only ─────────────────────
  # Fetched when the student opens the Account view, never on a timer. Every
  # number comes from the hub's own function or the hub's own query.
  rows_of <- function(df, row) lapply(seq_len(nrow(df)), function(i) row(df[i, , drop = FALSE]))
  number <- function(x) { x <- suppressWarnings(as.numeric(x)); if (length(x) == 1L && is.finite(x)) x else NULL }
  account <- function(user) {
    uid <- user$user_id
    course <- hub$gradebook_course(uid)
    # A grade the instructor requires the student to reveal stays out of the
    # course grade until the student reveals it (in the main app).
    imports <- q("SELECT ai.id, ai.assessment_name, ai.general_note, ai.adjustment_note, ai.gradebook_item,
                         COALESCE(ai.require_reveal,0) AS require_reveal,
                         av.field_key, av.field_label, av.value, av.note
                  FROM assessment_grade_imports ai JOIN assessment_grade_values av ON av.import_id=ai.id
                  WHERE LOWER(av.user_id)=LOWER(?) ORDER BY ai.imported_at DESC, ai.id DESC, av.field_key;", list(uid))
    revealed_ids <- as.integer(q("SELECT import_id FROM assessment_grade_reveals WHERE LOWER(user_id)=LOWER(?);", list(uid))$import_id)
    shown <- as.integer(imports$require_reveal) != 1L | as.integer(imports$id) %in% revealed_ids
    hidden_items <- unique(trimws(as.character(imports$gradebook_item[!shown])))
    grade <- hub$compute_student_grade(uid, exclude_assignments = hidden_items[!is.na(hidden_items) & nzchar(hidden_items)])
    categories <- if (nrow(grade$cats)) lapply(seq_len(nrow(grade$cats)), function(i) {
      items <- grade$items[grade$items$cat_idx == i & !is.na(grade$items$grade_pct), , drop = FALSE]
      list(name = grade$cats$category[i], weight = number(grade$cats$weight[i]), average = number(grade$cats$cat_avg[i]),
           points = number(grade$cats$contribution[i]),
           # Items are listed under a category that counts, as in the main app.
           items = if (isTRUE(grade$cats$weight[i] > 0)) rows_of(items, function(it)
             list(name = it$item_name, percent = number(it$grade_pct), score = number(it$score), out_of = number(it$max_score))) else list())
    }) else list()
    assessments <- lapply(unique(imports$id), function(id) {
      batch <- imports[imports$id == id, , drop = FALSE]
      if (!shown[match(id, imports$id)]) return(list(id = as.integer(id), name = batch$assessment_name[1], revealed = FALSE))
      text <- function(x) { x <- trimws(as.character(x %||% "")); if (length(x) && !is.na(x[1]) && nzchar(x[1])) x[1] else NULL }
      detail <- batch[!batch$field_key %in% c("final_grade", "overall_exam_note"), , drop = FALSE]
      list(name = batch$assessment_name[1], revealed = TRUE,
           final = number(batch$value[batch$field_key == "final_grade"][1]),
           notes = Filter(Negate(is.null), list(text(batch$general_note[1]),
                                                text(batch$note[batch$field_key == "overall_exam_note"][1]), text(batch$adjustment_note[1]))),
           parts = rows_of(detail, function(d) list(label = d$field_label, points = number(d$value))))
    })
    jobs <- q("SELECT wr.label AS round_label, jp.job_name AS job,
                      COALESCE(NULLIF(ja.scheduled_date,''), substr(ja.created_at,1,10)) AS job_date,
                      ja.assigned_wage AS wage, COALESCE(ja.status,'assigned') AS assignment_status,
                      COALESCE(ja.outcome,'') AS outcome, COALESCE(ja.tokens_awarded,0) AS tokens_awarded,
                      COALESCE((SELECT lse.outcome FROM live_score_events lse
                                WHERE lse.job_assignment_id=ja.id AND lse.event_kind='assignment' AND lse.committed_at IS NULL
                                ORDER BY lse.id DESC LIMIT 1),'') AS pending_outcome
               FROM job_assignments ja LEFT JOIN weekly_rounds wr ON wr.id=ja.round_id
               JOIN job_posts jp ON jp.id=ja.job_post_id
               WHERE ja.user_id=? ORDER BY ja.round_id DESC, ja.created_at DESC LIMIT 20;", list(uid))
    ledger <- q(paste0("SELECT amount, source_type, note, created_at FROM token_ledger WHERE user_id=? AND ",
                       hub$row_course_sql("token_ledger"), "=? ORDER BY created_at DESC LIMIT 60;"), list(uid, course))
    list(
      grade = list(overall = number(grade$overall), graded_weight = number(grade$graded_weight),
                   total_weight = number(grade$total_weight), categories = categories),
      assessments = assessments,
      jobs = rows_of(jobs, function(job) {
        status <- hub$assignment_history_state(job$outcome, job$assignment_status, job$pending_outcome)
        tokens <- if (hub$norm_key(job$outcome) %in% c("complete", "tried", "missed")) sprintf("%g", as.numeric(job$tokens_awarded))
                  else if (!is.na(job$wage) && status$code %in% c("outstanding", "pending")) sprintf("up to %g", as.numeric(job$wage)) else ""
        list(job = job$job, when = paste(Filter(function(x) !is.na(x) && nzchar(x), c(as.character(job$round_label), as.character(job$job_date))), collapse = " · "),
             status = status$label, open = !isTRUE(status$finalized), tokens = tokens)
      }),
      tokens = list(earned = number(hub$gross_participation_tokens(uid)), on_hand = number(hub$token_balance_in_course(uid)),
                    history = rows_of(ledger, function(row) list(date = substr(as.character(row$created_at), 1, 10), type = row$source_type %||% "",
                                                                  note = row$note %||% "", amount = number(row$amount)))))
  }
  # ── Assignments: problem sets still to hand in, read-only ──────────────────
  # The hub's own rule (account_pending_problem_sets), as on the Account tab.
  # The assignment portal is asked at most once a minute for the whole class,
  # not once per student, and each student is sent only their own rows.
  portal <- new.env()
  portal_status <- function(now = Sys.time()) {
    if (!is.null(portal$at) && as.numeric(difftime(now, portal$at, units = "secs")) < 60) return(portal$value)
    portal$value <- if (!isTRUE(hub$assignment_review_configured()))
      list(ok = FALSE, note = "Live assignment status is unavailable; showing what the gradebook knows.")
    else tryCatch(
      list(ok = TRUE, export = hub$assignment_review_gradebook_export(),
           schedules = hub$account_worker_schedules(hub$assignment_review_assignments()), note = "Assignment portal status is current."),
      error = function(e) list(ok = FALSE, note = "Could not reach the assignment portal; showing what the gradebook knows."))
    portal$at <- now
    portal$value
  }
  assignments <- function(user) {
    uid <- user$user_id
    problem_sets <- q("SELECT ps.name, ps.original_deadline, ps.solutions_posted_at,
                              COALESCE(ps.cloudflare_assignment_id,'') AS cloudflare_assignment_id
                       FROM problem_sets ps WHERE COALESCE(ps.active,1)=1
                       ORDER BY CASE WHEN ps.original_deadline IS NULL OR ps.original_deadline='' THEN 1 ELSE 0 END, ps.original_deadline ASC;")
    graded <- q(paste0("SELECT assignment_name FROM student_grades WHERE LOWER(user_id)=LOWER(?) AND grade_pct IS NOT NULL AND ",
                       hub$row_course_sql("student_grades"), "=?;"), list(uid, hub$gradebook_course(uid)))
    status <- portal_status()
    pending <- hub$account_pending_problem_sets(
      problem_sets, graded,
      if (isTRUE(status$ok)) hub$account_worker_progress(status$export, uid, user$display_name) else data.frame(),
      if (isTRUE(status$ok)) status$schedules else data.frame(), isTRUE(status$ok))
    list(note = status$note, checked = format(portal$at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
         pending = rows_of(pending, function(ps) {
           self_grading <- identical(as.character(ps$stage), "self_grading")
           list(name = ps$name, stage = if (self_grading) "Finish self-grading" else "Submit problem set",
                due = if (self_grading) ps$grading_due_at else ps$due_at,
                due_label = if (self_grading) "Self-grading due" else "Problem set due",
                solutions = if (!self_grading) ps$solutions_at else "",
                help = if (self_grading) "Your uploaded PDF is recorded. This reminder disappears after final self-grading submission."
                       else "Upload the completed problem set in the assignment portal.")
         }))
  }

  # A student reveals one of their own grades: the same single row the main
  # app writes. Only a grade that is theirs and waiting to be revealed.
  reveal_grade <- function(user, import_id) {
    import_id <- suppressWarnings(as.integer(import_id %||% NA))
    mine <- if (is.na(import_id)) data.frame() else q(
      "SELECT 1 FROM assessment_grade_imports ai JOIN assessment_grade_values av ON av.import_id=ai.id
       WHERE ai.id=? AND LOWER(av.user_id)=LOWER(?) AND COALESCE(ai.require_reveal,0)=1 LIMIT 1;", list(import_id, user$user_id))
    if (!nrow(mine)) return(list(ok = FALSE, message = "That grade is not waiting to be revealed."))
    hub$db_exec("INSERT OR IGNORE INTO assessment_grade_reveals(import_id,user_id) VALUES(?,?);", list(import_id, user$user_id))
    list(ok = TRUE, message = "Revealed.")
  }

  # ── Prices: what each spending option costs ────────────────────────────────
  # The hub's own price lists (spend_price_data), which the Spend tab draws
  # from too. The one purchase made here is a question fund contribution,
  # through the hub's fund_contribute(); every other purchase stays in the
  # main app.
  class_scope <- function(user) list(course = user$course, sections = user$section, scope_key = scope_key(user))
  prices <- function(user) {
    scope <- class_scope(user)
    if (!identical(as.character(hub$class_setting("spending_enabled", "1")), "1")) return(list(spending = FALSE))
    options <- hub$spend_options_for(scope$scope_key)
    # The pass on sale for the next class, and whether this student has it.
    offer <- if (isTRUE(options[["insurance"]])) hub$insurance_offer_for(scope$scope_key) else data.frame()
    pass <- if (nrow(offer) && !is.na(offer$id[1])) list(
      id = as.integer(offer$id[1]), class_date = offer$class_date[1], premium = number(offer$premium[1]), benefit = number(offer$benefit[1]),
      open = identical(as.character(offer$status[1]), "open"),
      bought = nrow(q("SELECT 1 FROM insurance_purchases WHERE product_id=? AND LOWER(user_id)=LOWER(?) LIMIT 1;", list(offer$id[1], user$user_id))) > 0)
    c(list(spending = TRUE, on_hand = number(hub$token_balance_in_course(user$user_id)), pass = pass,
           reweight_form = if (isTRUE(options[["reweight"]])) reweight_form(user),
           extension_form = if (isTRUE(options[["extension"]])) extension_form(user)),
      hub$spend_price_data(user$user_id, options, hub$fund_question_state(scope), scope$scope_key))
  }
  # Grade reweight: what the form offers, the price of one request, and the
  # request itself through the hub's reweight_checkout(). The fast page only
  # accepts the categories and assignments it offered.
  reweight_choices <- function() list(
    category = as.list(as.character(hub$parse_grade_categories()$name)),
    assignment = as.list(unique(as.character(unlist(hub$get_all_gradebook_items(), use.names = FALSE)))))
  reweight_form <- function(user) {
    pending <- hub$rw_pending_request(user$user_id)
    purchases <- hub$reweight_revision_choices(user$user_id)
    if (nrow(pending)) purchases <- purchases[purchases$id == pending$id, , drop = FALSE]
    c(list(max = hub$get_rw_max_points(), remaining = hub$rw_remaining_points(user$user_id),
           pending = if (nrow(pending)) as.integer(pending$points[1]),
           pending_id = if (nrow(pending)) as.integer(pending$id[1]),
           pending_revision = nrow(pending) > 0L && !is.na(pending$replaces_id[1]),
           revision_feedback = hub$reweight_revision_feedback(user$user_id),
           purchases = rows_of(purchases, function(row) list(id = as.integer(row$id),
             label = hub$reweight_revision_label(row$from_category, row$to_category, row$points)))),
      reweight_choices())
  }
  reweight_request <- function(body) {
    one <- function(x) if (is.character(x) && length(x) == 1L && !is.na(x)) x else ""
    level <- one(body$level)
    points <- suppressWarnings(as.integer(body$points %||% NA))
    offered <- if (level %in% c("category", "assignment")) unlist(reweight_choices()[[level]]) else character(0)
    list(ok = nzchar(one(body$from)) && one(body$from) %in% offered && one(body$to) %in% offered && length(points) == 1L && !is.na(points),
         from = one(body$from), to = one(body$to), level = level, points = points)
  }
  reweight_quote <- function(user, body) {
    ask <- reweight_request(body)
    if (!ask$ok) return(list(ok = FALSE, message = "Choose what to move from the lists."))
    if (identical(ask$from, ask$to)) return(list(ok = FALSE, message = "Choose two different things to move weight between."))
    check <- hub$validate_rw_request_points(user$user_id, ask$points)
    if (!check$ok) return(list(ok = FALSE, message = check$message))
    cost <- hub$rw_cost_for_request(user$user_id, ask$points, from = ask$from, to = ask$to, level = ask$level)
    if (!is.finite(cost) || cost <= 0) return(list(ok = FALSE, message = "Cost not configured for that point value."))
    list(ok = TRUE, cost = number(cost), on_hand = number(hub$token_balance_in_course(user$user_id)))
  }
  reweight_buy <- function(user, body) {
    ask <- reweight_request(body)
    if (!ask$ok) return(list(ok = FALSE, message = "Choose what to move from the lists."))
    # The student confirmed one price; a different price now means ask again.
    quoted <- suppressWarnings(as.numeric(body$cost %||% NA))
    now <- tryCatch(hub$rw_cost_for_request(user$user_id, ask$points, from = ask$from, to = ask$to, level = ask$level), error = function(e) NA_real_)
    if (length(quoted) != 1L || !is.finite(quoted) || !is.finite(now) || abs(quoted - now) > 1e-9)
      return(list(ok = FALSE, message = "The price changed. Check the price again."))
    outcome <- hub$reweight_checkout(user$user_id, user$display_name, scope_key(user), ask$from, ask$to, ask$level, ask$points)
    list(ok = identical(outcome$type, "message"), message = outcome$message)
  }
  # Extensions: the form, the price of one, buying, and taking one back, each
  # through the hub's own rule. Buying and refunding can call the assignment
  # portal, which this service waits for (up to 12 seconds).
  extension_form <- function(user) {
    pricing <- hub$extension_pricing_settings()
    sets <- q("SELECT id, name, original_deadline FROM problem_sets WHERE COALESCE(active,1)=1 ORDER BY original_deadline DESC;")
    held <- hub$extension_purchase_rows(user$user_id)
    list(step = number(pricing$step_hours), max = number(pricing$max_hours), shortcuts = as.list(as.numeric(pricing$shortcuts)),
         assignments = rows_of(sets, function(ps) list(id = as.integer(ps$id), name = ps$name, due = ps$original_deadline)),
         purchases = rows_of(held, function(r) list(id = as.integer(r$id), name = text_or(r$problem_set, "Assignment"), hours = number(r$hours),
                                                    cost = number(r$cost), bought = r$purchased_at, status = trimws(r$status), action = r$action)))
  }
  extension_quote <- function(user, body) {
    pricing <- hub$extension_pricing_settings()
    hours <- suppressWarnings(as.numeric(body$hours %||% NA))
    if (length(hours) != 1L || !is.finite(hours) || hours <= 0 || hours > pricing$max_hours)
      return(list(ok = FALSE, message = sprintf("Choose between %g and %g hours.", pricing$step_hours, pricing$max_hours)))
    if (abs(hours / pricing$step_hours - round(hours / pricing$step_hours)) > 1e-8)
      return(list(ok = FALSE, message = sprintf("Hours must use %g-hour increments.", pricing$step_hours)))
    cost <- hub$extension_cost_for_hours(hours, pricing)
    if (!is.finite(cost) || cost <= 0) return(list(ok = FALSE, message = "Extension cost is not configured."))
    ps <- q("SELECT original_deadline FROM problem_sets WHERE id=? AND COALESCE(active,1)=1;", list(suppressWarnings(as.integer(body$assignment %||% NA))))
    if (!nrow(ps)) return(list(ok = FALSE, message = "Select an active assignment."))
    deadline <- hub$extension_deadline(ps$original_deadline[1])
    list(ok = TRUE, cost = number(cost), on_hand = number(hub$token_balance_in_course(user$user_id)),
         late = !is.na(deadline) && deadline <= Sys.time())
  }
  extension_buy <- function(user, body) {
    quote <- extension_quote(user, body)
    if (!isTRUE(quote$ok)) return(quote)
    # The student confirmed one price; a different price now means ask again.
    shown <- suppressWarnings(as.numeric(body$cost %||% NA))
    if (length(shown) != 1L || !is.finite(shown) || abs(shown - quote$cost) > 1e-9)
      return(list(ok = FALSE, message = "The price changed. Check the price again."))
    outcome <- hub$extension_checkout(user$user_id, user$display_name, scope_key(user), body$assignment, body$hours)
    list(ok = isTRUE(outcome$bought), message = outcome$message)
  }
  extension_undo <- function(user, body) {
    outcome <- if (identical(body$ask, TRUE)) hub$extension_refund_request(user$user_id, body$id)
               else hub$extension_refund(user$user_id, user$display_name, body$id)
    list(ok = identical(outcome$type, "message"), message = outcome$message)
  }
  # Both paired games use the same rules and store their records independently.
  paired_game <- function(user, game) {
    course <- text_or(user$course, ""); section <- text_or(user$section, "")
    read <- function(sql, params) q(hub$coordination_sql(sql, game), params)
    r <- hub$price_war_game_state(read, course, section, game)$round
    if (!nrow(r)) return(list(round = NULL))
    status <- as.character(r$status[1])
    counts <- if (identical(status, "revealed")) hub$price_war_pair_counts(read, course, section, r$round[1])
    paid <- if (identical(status, "revealed") && identical(game, "prisoners_dilemma"))
      read("SELECT payout FROM price_war_payouts WHERE course=? AND section=? AND round=? AND user_id=?;",
           list(course, section, r$round[1], user$user_id))
    list(round = as.integer(r$round[1]), status = status, open = identical(status, "open"),
         mine = hub$coordination_choice_label(hub$price_war_my_choice(read, course, section, r$round[1], user$user_id), game),
         counts = if (!is.null(counts)) rows_of(counts, function(row)
           list(pair = hub$coordination_pair_labels(row$pair, game), count = as.integer(row$count))),
         payout = if (!is.null(paid) && nrow(paid)) paid$payout[1])
  }
  paired_move <- function(user, action, game = "price_war", expected_round = NULL) {
    course <- text_or(user$course, ""); section <- text_or(user$section, "")
    action <- if (is.character(action) && length(action) == 1L) action else ""
    if (identical(game, "prisoners_dilemma")) {
      if (!is.numeric(expected_round) || length(expected_round) != 1L) return(list(ok = FALSE, message = "Choose a round first."))
      action <- switch(action, Cooperate = "High", Defect = "Low", withdraw = "withdraw", "")
    }
    con <- hub$main_con()
    read <- function(sql, params) DBI::dbGetQuery(con, hub$coordination_sql(sql, game), params = params)
    write <- function(sql, params) DBI::dbExecute(con, hub$coordination_sql(sql, game), params = params)
    message <- DBI::dbWithTransaction(con, {
      if (identical(action, "withdraw")) hub$price_war_withdraw(read, write, course, section, user$user_id, game, expected_round)
      else hub$price_war_play(read, write, course, section, user$user_id, user$display_name, action, game, expected_round)
    })
    list(ok = !is.null(message), message = message %||% "Choices are not being accepted right now.")
  }
  active_game <- function(user) {
    state <- q("SELECT active_game FROM scope_arcade_state WHERE scope_key=? LIMIT 1;", list(scope_key(user)))
    if (nrow(state)) text_or(state$active_game[1], "") else ""
  }
  bonus_round <- function(user) {
    r <- q("SELECT * FROM olig_settings WHERE id=1;")
    course <- text_or(user$course, "")
    home_section <- text_or(user$section, "")
    if (!nrow(r) || !identical(r$current_game[1], "bonus") || !nzchar(course) || !nzchar(home_section) ||
        !identical(hub$bonus_scope_key(r$section[1]), hub$bonus_scope_key(home_section)) ||
        !identical(hub$bonus_owner(q, r$current_round[1], r$section[1]), hub$bonus_scope_key(course)))
      return(NULL)
    r
  }
  bonus_view <- function(user, r) {
    rd <- as.integer(r$current_round[1])
    section <- r$section[1]
    terms <- hub$bonus_round_terms(r)
    status <- r$round_status[1]
    uid <- user$user_id
    mine <- q("SELECT contribute, club_choice, club_final_balance FROM olig_submissions
               WHERE round=? AND game='bonus' AND user_id=? AND (section=? OR section IS NULL);",
              list(rd, uid, section))
    my_choice <- if (nrow(mine)) list(contribution = mine$contribute[1], club = mine$club_choice[1])
    enrolled <- if (identical(terms$mode, "section") && identical(terms$structure, "shared_pot"))
      nrow(hub$bonus_enrolled(q, user$course, section)) else NA_integer_
    result <- NULL
    named <- NULL
    if (identical(status, "revealed")) {
      paid <- q("SELECT payout FROM olig_payouts WHERE round=? AND game='bonus' AND user_id=?
                 AND (section=? OR section IS NULL) ORDER BY id LIMIT 1;", list(rd, uid, section))
      result <- list(credited = if (nrow(paid)) paid$payout[1])
      if (identical(terms$structure, "shared_pot")) {
        subs <- q("SELECT display_name, COALESCE(contribute,0) AS contribute FROM olig_submissions
                   WHERE round=? AND game='bonus' AND (section=? OR section IS NULL) ORDER BY display_name;",
                  list(rd, section))
        share <- hub$bonus_share_terms(r, subs$contribute, enrolled)
        result$denominator <- share$denominator
        eligible <- if (identical(terms$mode, "threshold")) nrow(mine) && mine$contribute[1] >= terms$threshold
                    else nrow(mine) || (!is.na(enrolled) && enrolled > 0L)
        result$share <- if (eligible) round(share$share * 2) / 2
        if (isTRUE(r$show_contributions[1] == 1L))
          named <- rows_of(subs, function(row) list(name = text_or(row$display_name, "Student"), amount = row$contribute))
      } else if (nrow(mine)) result$end_balance <- mine$club_final_balance[1]
    }
    c(list(round = rd, status = status, balance = hub$bonus_balance(q, uid), enrolled = enrolled, mine = my_choice,
           result = result, named = named), terms)
  }
  risk <- hub$lite_risk
  risk_query <- function(sql, params) DBI::dbGetQuery(hub$main_con(), sql, params = params)
  risk_exec <- function(sql, params = NULL) {
    if (is.null(params)) DBI::dbExecute(hub$main_con(), sql)
    else DBI::dbExecute(hub$main_con(), sql, params = params)
  }
  risk_insurance <- function(user) {
    r <- risk$risk_latest_round(risk_query, text_or(user$course, ""), text_or(user$section, ""))
    if (!nrow(r)) return(list(round = NULL))
    mine <- risk$risk_my_choice(risk_query, r, user$user_id)
    terms <- if (nrow(mine) && r$status[1] %in% c("closed", "settled", "revealed")) {
      list(balance = mine$starting_balance[1], loss = mine$loss_amount[1], premium = mine$posted_premium[1])
    } else risk$risk_terms(risk_query, r, user$user_id)
    outcome <- if (identical(r$status[1], "revealed"))
      risk_query("SELECT shocked, net_change, end_balance FROM risk_insurance_outcomes
         WHERE course=? AND section=? AND round=? AND user_id=?;",
        list(r$course[1], r$section[1], r$round[1], user$user_id))
    c(list(round = as.integer(r$round[1]), status = r$status[1], probability = r$probability[1],
           loss_rule = if (r$loss_type[1] == "percent") paste0(risk$risk_format_tokens(100 * r$loss_value[1]), "% of your starting balance")
                       else paste0(risk$risk_format_tokens(r$loss_value[1]), " tokens"),
           mine = if (nrow(mine)) list(max_premium = mine$max_premium[1], purchased = mine$purchased[1] == 1L,
                                      premium = mine$posted_premium[1]),
           outcome = if (!is.null(outcome) && nrow(outcome)) as.list(outcome[1, ])), terms)
  }
  risk_move <- function(user, body) {
    risk$risk_save_choice(risk_query, risk_exec, text_or(user$course, ""), text_or(user$section, ""),
                          user$user_id, user$display_name, body$round, body$max_premium,
                          function() identical(active_game(user), "club-insurance-game"))
  }

  # Serve the browser-only pilots from the same source as the Worker.
  activity_dir <- file.path(lite_dir, "..", "lightweight-apps", "public")
  activity_assets <- c(
    "/activities/airplanes-game/" = "airplanes-game/index.html",
    "/activities/tax-incidence/" = "tax-incidence/index.html",
    "/activities/styles.css" = "styles.css",
    "/activities/modules/airplanes-game.js" = "modules/airplanes-game.js",
    "/activities/modules/tax-incidence.js" = "modules/tax-incidence.js"
  )
  activity_ready <- function(id) {
    needed <- c(paste0(id, "/index.html"), paste0("modules/", id, ".js"), "styles.css")
    all(file.exists(file.path(activity_dir, needed)))
  }
  airplanes_ready <- activity_ready("airplanes-game")
  tax_ready <- activity_ready("tax-incidence")

  # The hub's catalog and the running activity for the student's class.
  games <- function(user) {
    live <- active_game(user)
    bonus <- if (identical(live, "bonus_pot")) bonus_round(user)
    class_query <- paste0("?course=", utils::URLencode(text_or(user$course, ""), reserved = TRUE),
                          "&section=", utils::URLencode(text_or(user$section, ""), reserved = TRUE))
    list(live = live, price_war = if (identical(live, "price_war")) paired_game(user, live),
         prisoners_dilemma = if (identical(live, "prisoners_dilemma")) paired_game(user, live),
         bonus_pot = if (!is.null(bonus)) bonus_view(user, bonus),
         risk_insurance = if (identical(live, "club-insurance-game")) risk_insurance(user),
         games = lapply(hub$GAMES, function(g) {
           is_live <- identical(g$id, live)
           card <- list(id = g$id, label = g$label, desc = g$desc, live = is_live)
           if (is_live && g$id %in% c("price_war", "prisoners_dilemma")) return(c(card, list(here = TRUE)))
           if (is_live && identical(g$id, "bonus_pot") && !is.null(bonus)) return(c(card, list(here = TRUE)))
           if (is_live && identical(g$id, "club-insurance-game"))
             return(c(card, list(here = TRUE, results = paste0(g$url, class_query, "&view=results"))))
           if (identical(g$id, "review-quiz")) return(c(card, list(view = "quiz")))
           if (airplanes_ready && identical(g$id, "airplanes-game"))
             return(c(card, list(url = "activities/airplanes-game/")))
           url <- if (is.null(g$url)) "/class-job-market/" else if (is_live && isTRUE(g$embedded)) paste0(g$url, class_query) else g$url
           c(card, list(url = if (is_live || identical(g$type, "either") || !isTRUE(g$embedded)) url))
         }),
         demos = lapply(hub$DEMOS, function(d) {
           url <- if (tax_ready && identical(d$id, "tax-incidence")) "activities/tax-incidence/" else d$url
           list(label = d$label, desc = d$desc, url = url)
         }))
  }
  buy_pass <- function(user, product_id) {
    outcome <- hub$insurance_checkout(user$user_id, user$display_name, scope_key(user), product_id)
    list(ok = identical(outcome$type, "message"), message = outcome$message)
  }

  # ── Exam questions: the fund and what it has revealed ──────────────────────
  # Paying goes through the hub's fund_contribute(). A question's text and
  # exhibit are sent only once the class has revealed it; answers and rubrics
  # are never sent.
  chance_text <- function(draw, pool) {
    draw <- suppressWarnings(as.integer(draw)); pool <- suppressWarnings(as.integer(pool))
    if (is.finite(draw) && is.finite(pool) && pool > 0) sprintf("%d of %d drawn (%.0f%% chance)", draw, pool, 100 * draw / pool) else "draw probability not specified"
  }
  text_or <- function(x, missing) { x <- as.character(x %||% ""); if (length(x) && !is.na(x[1]) && nzchar(trimws(x[1]))) x[1] else missing }
  exhibit_of <- function(json) {
    exhibit <- tryCatch(jsonlite::fromJSON(text_or(json, ""), simplifyVector = FALSE), error = function(e) NULL)
    type <- text_or(exhibit$type, "")
    if (identical(type, "table")) return(list(type = "table", caption = text_or(exhibit$caption, ""), notes = text_or(exhibit$notes, ""),
      columns = as.list(as.character(unlist(exhibit$columns))), rows = lapply(exhibit$rows %||% list(), function(row) as.list(as.character(unlist(row))))))
    src <- text_or(exhibit$data_uri, "")
    # The same image types the main app accepts.
    if (identical(type, "image") && grepl("^data:image/(svg\\+xml|png|jpeg|webp);base64,", src))
      return(list(type = "image", caption = text_or(exhibit$caption, ""), alt = text_or(exhibit$alt, ""), src = src))
    NULL
  }
  questions <- function(user) {
    scope <- class_scope(user)
    offered <- identical(as.character(hub$class_setting("spending_enabled", "1")), "1") && isTRUE(hub$spend_options_for(scope$scope_key)[["flex_question"]])
    state <- hub$fund_question_state(scope)
    list(offered = offered, on_hand = number(hub$token_balance_in_course(user$user_id)), many = length(state$funds) > 1L,
         funds = lapply(state$funds, function(fund) {
           open <- nrow(fund$next_question) > 0
           list(key = fund$exam_key, label = fund$exam_label, total = as.integer(fund$total), revealed_n = as.integer(fund$unlocked_n),
                collecting = if (open && offered) list(
                  question = fund$unlocked_n + 1L, pool = text_or(fund$next_question$draw_group[1], "—"),
                  chance = chance_text(fund$next_question$draw_count[1], fund$next_question$pool_size[1]),
                  price = number(fund$target), paid = number(fund$funded), remaining = number(fund$remaining)),
                revealed = rows_of(fund$unlocked, function(row) list(
                  topic = text_or(row$topic, "Topic unspecified"), pool = text_or(row$draw_group, "—"),
                  chance = chance_text(row$draw_count, row$pool_size), text = text_or(row$question_text, ""), exhibit = exhibit_of(row$exhibit_json))))
         }))
  }
  contribute <- function(user, exam_key, amount) {
    outcome <- hub$fund_contribute(user$user_id, user$display_name, class_scope(user),
                                   if (is.character(exam_key) && length(exam_key) == 1L && nzchar(exam_key)) exam_key else NULL,
                                   suppressWarnings(as.numeric(amount %||% NA)))
    list(ok = identical(outcome$type, "message") && isTRUE(outcome$changed), message = outcome$message)
  }
  save_bids <- function(user, bids) {
    scope <- scope_key(user)
    round <- round_row(scope)
    status <- bidding_status(round)
    if (!isTRUE(status$open)) return(list(ok = FALSE, message = status$message))
    rid <- as.integer(round$id[1])
    allowed <- as.integer(wage_posts(rid)$job_post_id)
    saved <- 0L
    for (key in names(bids)) {
      post_id <- suppressWarnings(as.integer(key))
      value <- suppressWarnings(as.numeric(bids[[key]] %||% NA_real_))
      if (is.na(post_id) || !post_id %in% allowed || length(value) != 1L || !is.finite(value) || value < 0) next
      hub$db_exec(
        "INSERT INTO job_wage_bids(round_id, job_post_id, user_id, min_wage) VALUES(?,?,?,?)
         ON CONFLICT(round_id, job_post_id, user_id)
         DO UPDATE SET min_wage=excluded.min_wage, submitted_at=CURRENT_TIMESTAMP;",
        list(rid, post_id, user$user_id, value))
      saved <- saved + 1L
    }
    list(ok = TRUE, message = sprintf("Saved %d wage bid%s.", saved, if (saved == 1L) "" else "s"), saved = saved)
  }

  # ── Instructor tracker ──────────────────────────────────────────────────────
  # A fast page for the in-class loop: cold calls, voluntary contributions, and
  # the job draw, showing jobs to students, scoring, and committing scores. Every
  # one of these runs the hub's own rule, so the two trackers cannot disagree.
  # Previews, manual assignments, offers, token release, and repairs stay in the
  # main app.
  session_instructor <- function(req) {
    row <- hub$lookup_token(session_token(req))
    if (!nrow(row) || as.integer(row$active[1] %||% 1L) == 0L || as.integer(row$is_admin[1] %||% 0L) != 1L ||
        as.integer(row$is_demo[1] %||% 0L) == 1L) return(NULL)
    roles <- hub$admin_assignments_for(row$user_id[1])
    if (!nrow(roles)) return(NULL)
    list(user_id = row$user_id[1], name = row$display_name[1], roles = roles,
         course = row$course[1] %||% "", section = row$section[1] %||% "")
  }
  may_run <- function(instructor, course, section) {
    roles <- instructor$roles
    course_key <- hub$norm_key(course); section_key <- hub$norm_key(section)
    any(roles$role == "super_admin") ||
      any(roles$role == "course_admin" & hub$norm_key(roles$course) == course_key) ||
      any(roles$role == "section_admin" & hub$norm_key(roles$course) == course_key & hub$norm_key(roles$section) == section_key)
  }
  class_list <- function(instructor) {
    rows <- q("SELECT DISTINCT course, section FROM users
               WHERE COALESCE(active,1)=1 AND COALESCE(is_admin,0)=0 AND COALESCE(is_demo,0)=0
                 AND TRIM(COALESCE(course,''))<>'' AND TRIM(COALESCE(section,''))<>''
               ORDER BY course, section;")
    if (!nrow(rows)) return(list())
    keep <- vapply(seq_len(nrow(rows)), function(i) may_run(instructor, rows$course[i], rows$section[i]), logical(1))
    rows <- rows[keep, , drop = FALSE]
    lapply(seq_len(nrow(rows)), function(i) list(course = rows$course[i], section = rows$section[i]))
  }
  class_students <- function(course, section) {
    rows <- q("SELECT user_id, display_name, course, section FROM users
               WHERE COALESCE(active,1)=1 AND COALESCE(is_admin,0)=0 AND COALESCE(is_demo,0)=0
               ORDER BY display_name;")
    rows[hub$norm_key(rows$course) == hub$norm_key(course) & hub$norm_key(rows$section) == hub$norm_key(section), , drop = FALSE]
  }
  class_context <- function(course, section) {
    user <- list(course = course, section = section)
    list(course = hub$norm_key(course), sections = hub$norm_key(section), scope = scope_key(user), level = "auto")
  }
  tracker_state <- function(course, section) {
    context <- class_context(course, section)
    round <- round_row(context$scope)
    students <- class_students(course, section)
    if (!nrow(round)) return(list(course = course, section = section, round = NULL, students = list(),
                                  volunteer_jobs = list(), assignments = list(), open_jobs = list(), pending = 0L))
    rid <- as.integer(round$id[1])
    absent <- hub$norm_key(q("SELECT user_id FROM round_absences WHERE round_id=?;", list(rid))$user_id)
    events <- q("SELECT user_id, event_kind, outcome, COALESCE(tokens,0) tokens FROM live_score_events WHERE round_id=?;", list(rid))
    count <- function(uid, kind) sum(hub$norm_key(events$user_id) == hub$norm_key(uid) & events$event_kind == kind)
    volunteer_posts <- q(
      "SELECT jp.id, jp.job_name FROM job_posts jp LEFT JOIN job_categories jc ON jc.id=jp.category_id
       WHERE jp.round_id=? AND COALESCE(jp.active,1)=1 AND (COALESCE(jc.voluntary,0)=1 OR COALESCE(jp.voluntary,0)=1)
       ORDER BY jp.display_order, jp.job_name;", list(rid))
    assignments <- q(
      "SELECT ja.id, ja.user_id, u.display_name, jp.job_name, ABS(ja.assigned_wage) AS wage,
              COALESCE(ja.status,'assigned') AS status, COALESCE(ja.outcome,'') AS outcome,
              COALESCE(NULLIF(ja.selection_time,''), NULLIF(jp.selection_time,''), 'any') AS timing,
              (SELECT lse.outcome FROM live_score_events lse
                WHERE lse.job_assignment_id=ja.id AND lse.committed_at IS NULL ORDER BY lse.id DESC LIMIT 1) AS queued
       FROM job_assignments ja JOIN users u ON u.user_id=ja.user_id JOIN job_posts jp ON jp.id=ja.job_post_id
       WHERE ja.round_id=? AND COALESCE(ja.status,'assigned')='assigned'
       ORDER BY jp.display_order, jp.job_name, u.display_name;", list(rid))
    assignments <- assignments[hub$norm_key(assignments$user_id) %in% hub$norm_key(students$user_id), , drop = FALSE]
    waiting <- q("SELECT lse.id, lse.user_id, u.display_name, lse.event_kind, lse.outcome
                  FROM live_score_events lse JOIN users u ON u.user_id=lse.user_id
                  WHERE lse.committed_at IS NULL ORDER BY lse.id;")
    waiting <- waiting[hub$norm_key(waiting$user_id) %in% hub$norm_key(students$user_id), , drop = FALSE]
    pending <- nrow(waiting)
    # Jobs in the draw that still have an empty slot, so one can be drawn alone.
    open_jobs <- q(
      "SELECT jp.id, jp.job_name, COALESCE(jp.slots,1) - (SELECT COUNT(*) FROM job_assignments ja
                WHERE ja.round_id=jp.round_id AND ja.job_post_id=jp.id AND COALESCE(ja.status,'assigned')='assigned') AS open
       FROM job_posts jp WHERE jp.round_id=? AND COALESCE(jp.active,1)=1 AND COALESCE(jp.in_draw,1)=1
       ORDER BY COALESCE(jp.display_order,99), jp.id;", list(rid))
    open_jobs <- open_jobs[open_jobs$open > 0, , drop = FALSE]
    shown <- q("SELECT COALESCE(timing,'start') timing FROM assignment_timing_reveals
                WHERE round_id=? AND COALESCE(revealed,0)=1 AND LOWER(TRIM(section))=?;",
               list(rid, hub$norm_key(section)))$timing
    list(
      course = course, section = section,
      round = list(label = round$label[1] %||% "", class_date = round$class_date[1] %||% "",
                   practice = isTRUE(as.integer(round$practice_no_points[1] %||% 0L) == 1L)),
      wages = list(answer = hub$cold_call_wage_for(rid, "answer"), board = hub$cold_call_wage_for(rid, "board")),
      cold_call_by_bid = hub$cold_call_bidders_only(),
      run_sheet = hub$class_run_sheet(context$scope, rid, students),
      deviation_kinds = lapply(names(hub$DEVIATION_KINDS), function(k) list(kind = k, label = hub$DEVIATION_KINDS[[k]])),
      paid_volunteer_limit = identical(as.character(hub$resolve_setting("volunteer_paid_cap", "0", with_scope = TRUE)$value), "1"),
      students = lapply(seq_len(nrow(students)), function(i) list(
        user_id = students$user_id[i], name = students$display_name[i],
        absent = hub$norm_key(students$user_id[i]) %in% absent,
        cold_calls = count(students$user_id[i], "cold_call"), volunteered = count(students$user_id[i], "participation"))),
      volunteer_jobs = lapply(seq_len(nrow(volunteer_posts)), function(i) list(
        job_post_id = as.integer(volunteer_posts$id[i]), job_name = volunteer_posts$job_name[i])),
      assignments = lapply(seq_len(nrow(assignments)), function(i) list(
        assignment_id = as.integer(assignments$id[i]), name = assignments$display_name[i], job_name = assignments$job_name[i],
        wage = as.numeric(assignments$wage[i]), timing = assignments$timing[i],
        outcome = if (nzchar(assignments$outcome[i])) assignments$outcome[i] else NULL,
        queued = if (is.na(assignments$queued[i])) NULL else assignments$queued[i])),
      open_jobs = lapply(seq_len(nrow(open_jobs)), function(i) list(
        job_post_id = as.integer(open_jobs$id[i]), job_name = open_jobs$job_name[i], open = as.integer(open_jobs$open[i]))),
      shown = list(start = "start" %in% shown, end = "end" %in% shown),
      last_pending = if (pending) sprintf("%s (%s)", waiting$display_name[pending], waiting$outcome[pending]) else NULL,
      pending = as.integer(pending))
  }
  tracker_action <- function(instructor, course, section, action, body) {
    context <- class_context(course, section)
    round <- round_row(context$scope)
    if (!nrow(round)) return(list(ok = FALSE, message = "No class date is selected for this section."))
    rid <- as.integer(round$id[1])
    students <- class_students(course, section)
    in_class <- function(uid) nzchar(uid) && hub$norm_key(uid) %in% hub$norm_key(students$user_id)
    name_of <- function(uid) students$display_name[hub$norm_key(students$user_id) == hub$norm_key(uid)][1]
    absent <- hub$norm_key(q("SELECT user_id FROM round_absences WHERE round_id=?;", list(rid))$user_id)
    uid <- as.character(body$user_id %||% "")

    if (identical(action, "draw")) {
      # The same first steps as the main tracker's draw: freeze the date's
      # wages and close bidding, then pick among the students who are present.
      hub$freeze_class_wages(rid)
      hub$close_bidding_after_draw(rid)
      skip <- hub$norm_key(as.character(unlist(body$exclude %||% character(0))))
      pool <- students[!hub$norm_key(students$user_id) %in% c(absent, skip), , drop = FALSE]
      by_bid <- hub$cold_call_bidders_only()
      kind <- if (by_bid) as.character(body$kind %||% "answer") else NULL
      if (by_bid && !kind %in% c("answer", "board")) return(list(ok = FALSE, message = "Unknown cold-call kind."))
      pool <- hub$cold_call_eligible(rid, pool, kind)
      if (!nrow(pool)) return(list(ok = FALSE, message = if (by_bid)
        sprintf("No present student bid at or below the wage for %s. Take a volunteer instead.",
                if (identical(kind, "board")) "board work" else "an answer")
        else "No students are available to call."))
      pick <- pool[sample.int(nrow(pool), 1L), ]
      return(list(ok = TRUE, drawn = list(user_id = pick$user_id, name = pick$display_name, kind = kind)))
    }
    keep_class <- function(rows) {
      if (!nrow(rows)) return(rows)
      rows[hub$norm_key(rows$course) == hub$norm_key(course) & hub$norm_key(rows$section) == hub$norm_key(section), , drop = FALSE]
    }
    if (identical(action, "deviation")) {
      result <- hub$log_deviation(context$scope, rid, as.character(body$kind %||% ""), body$note %||% "", instructor$user_id)
      return(list(ok = isTRUE(result$ok), message = result$message))
    }
    if (identical(action, "draw_jobs")) {
      timing <- as.character(body$timing %||% "all")
      if (!timing %in% c("all", "start", "during", "end")) return(list(ok = FALSE, message = "Unknown draw."))
      by_date <- identical(as.character(hub$resolve_setting("draw_uses_date_settings", "0", with_scope = TRUE)$value), "1")
      result <- hub$run_job_draw(round, timing, keep_class, by_date)
      return(list(ok = isTRUE(result$ok) && isTRUE(result$changed), message = result$message))
    }
    if (identical(action, "reveal")) {
      which <- as.character(body$timing %||% "all")
      if (!which %in% c("all", "start", "end")) return(list(ok = FALSE, message = "Unknown choice."))
      now <- hub$toggle_section_reveal(rid, section, which)
      return(list(ok = TRUE, message = if (now == 1L) "Students can now see their jobs." else "Jobs are hidden from students."))
    }
    if (identical(action, "commit")) {
      applied <- hub$commit_pending_scores(keep_class)
      return(list(ok = TRUE, message = if (is.na(applied)) "Nothing was waiting."
                  else sprintf("Committed %d score%s.", applied, if (applied == 1L) "" else "s")))
    }
    if (identical(action, "undo")) {
      waiting <- keep_class(q("SELECT lse.id, u.display_name, u.course, u.section, lse.outcome
                               FROM live_score_events lse JOIN users u ON u.user_id=lse.user_id
                               WHERE lse.committed_at IS NULL ORDER BY lse.id;"))
      if (!nrow(waiting)) return(list(ok = FALSE, message = "Nothing waiting to undo."))
      last <- waiting[nrow(waiting), ]
      hub$db_exec("DELETE FROM live_score_events WHERE id=? AND committed_at IS NULL;", list(as.integer(last$id)))
      return(list(ok = TRUE, message = sprintf("Removed %s (%s).", last$display_name, last$outcome)))
    }
    if (identical(action, "draw_job")) {
      by_date <- identical(as.character(hub$resolve_setting("draw_uses_date_settings", "0", with_scope = TRUE)$value), "1")
      result <- hub$run_job_draw(round, "all", keep_class, by_date,
                                 post_id = suppressWarnings(as.integer(body$job_post_id %||% NA)))
      return(list(ok = isTRUE(result$ok) && isTRUE(result$changed), message = result$message))
    }
    if (action %in% c("job_pass", "job_absent", "job_redraw")) {
      assign_id <- suppressWarnings(as.integer(body$assignment_id %||% NA))
      owner <- q("SELECT user_id, round_id FROM job_assignments WHERE id=?;", list(assign_id))
      if (!nrow(owner) || owner$round_id[1] != rid || !in_class(owner$user_id[1]))
        return(list(ok = FALSE, message = "That assignment is not on today's list for this section."))
      result <- hub$redraw_job(assign_id, scope_filter = keep_class,
                               reason = switch(action, job_pass = "passed", job_redraw = "redrawn", "absent"))
      return(list(ok = isTRUE(result$ok) && isTRUE(result$changed), message = result$message))
    }
    if (!in_class(uid) && !identical(action, "assignment"))
      return(list(ok = FALSE, message = "That student is not in this section."))

    if (identical(action, "cold_call")) {
      kind <- as.character(body$kind %||% "")
      if (kind %in% c("answer", "board")) {
        # With bidders-only cold calls, only a student whose bid cleared that
        # kind's wage can be paid for it, whatever the page sent.
        if (hub$cold_call_bidders_only() &&
            !nrow(hub$cold_call_eligible(rid, students[hub$norm_key(students$user_id) == hub$norm_key(uid), , drop = FALSE], kind)))
          return(list(ok = FALSE, message = sprintf("%s did not bid at or below the wage for %s.", name_of(uid),
                                                    if (kind == "board") "board work" else "an answer")))
        tokens <- hub$queue_cold_call(rid, uid, kind, instructor$user_id)
        return(list(ok = TRUE, message = sprintf("%s: %s recorded.", name_of(uid), if (kind == "answer") "answer" else "board work")))
      }
      if (identical(kind, "pass")) {
        insured <- q("SELECT COUNT(*) n FROM insurance_purchases ip JOIN insurance_products p ON p.id=ip.product_id
                      WHERE p.round_id=? AND p.status IN ('open','closed') AND LOWER(ip.user_id)=LOWER(?)
                        AND NOT EXISTS (SELECT 1 FROM insurance_claims ic WHERE ic.product_id=ip.product_id
                                        AND LOWER(ic.user_id)=LOWER(ip.user_id));", list(rid, uid))$n[1]
        if (as.integer(insured %||% 0L) > 0L)
          return(list(ok = FALSE, message = sprintf("%s holds Pass Insurance for today. Record this pass in the main tracker so the claim is paid.", name_of(uid))))
        hub$db_exec("INSERT INTO live_score_events(round_id,user_id,event_kind,outcome,tokens,logged_by,committed_at,tokens_credited)
                     VALUES(?,?,'cold_call','pass',0,?,datetime('now'),1);", list(rid, uid, instructor$user_id))
        return(list(ok = TRUE, message = sprintf("%s passed.", name_of(uid))))
      }
      return(list(ok = FALSE, message = "Unknown cold-call result."))
    }
    if (identical(action, "volunteer")) {
      outcome <- as.character(body$outcome %||% "")
      if (!outcome %in% c("succeed", "try", "miss")) return(list(ok = FALSE, message = "Unknown result."))
      capped <- identical(as.character(hub$resolve_setting("volunteer_paid_cap", "0", with_scope = TRUE)$value), "1")
      result <- hub$queue_volunteer_event(round, suppressWarnings(as.integer(body$job_post_id %||% NA)), uid, outcome,
                                          instructor$user_id, pay_capped = capped)
      if (!isTRUE(result$ok)) return(list(ok = FALSE, message = result$message))
      return(list(ok = TRUE, message = if (result$tokens < result$uncapped)
        sprintf("%s recorded, unpaid: already paid for a contribution today.", name_of(uid))
        else sprintf("%s recorded.", name_of(uid))))
    }
    if (identical(action, "absent")) {
      hub$db_exec("INSERT OR REPLACE INTO round_absences(round_id,user_id,marked_at) VALUES(?,?,CURRENT_TIMESTAMP);", list(rid, uid))
      return(list(ok = TRUE, message = sprintf("%s marked absent for today.", name_of(uid))))
    }
    if (identical(action, "assignment")) {
      assign_id <- suppressWarnings(as.integer(body$assignment_id %||% NA))
      outcome <- as.character(body$outcome %||% "")
      owner <- q("SELECT user_id, round_id FROM job_assignments WHERE id=?;", list(assign_id))
      if (!nrow(owner) || owner$round_id[1] != rid || !in_class(owner$user_id[1]) || !outcome %in% c("complete", "tried", "missed"))
        return(list(ok = FALSE, message = "That assignment is not on today's list for this section."))
      result <- hub$queue_assignment_score(assign_id, outcome, instructor$user_id)
      return(list(ok = isTRUE(result$ok), message = result$message))
    }
    list(ok = FALSE, message = "Unknown action.")
  }

  index_path <- file.path(lite_dir, "public", "index.html")
  tracker_path <- file.path(lite_dir, "public", "tracker.html")
  page <- function(path, content_type = "text/html") list(
    status = 200L,
    headers = list("Content-Type" = paste0(content_type, "; charset=utf-8"), "Cache-Control" = "no-cache",
                   "X-Content-Type-Options" = "nosniff", "Referrer-Policy" = "same-origin",
                   "Content-Security-Policy" = "default-src 'self'; img-src 'self' data:; style-src 'self' 'unsafe-inline'; script-src 'self' 'unsafe-inline'; frame-ancestors 'none'"),
    body = paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
  query_value <- function(req, name) {
    pairs <- strsplit(sub("^\\?", "", req$QUERY_STRING %||% ""), "&", fixed = TRUE)[[1]]
    hit <- pairs[startsWith(pairs, paste0(name, "="))]
    if (!length(hit)) "" else utils::URLdecode(gsub("+", " ", sub("^[^=]*=", "", hit[1]), fixed = TRUE))
  }
  handle <- function(req) {
    path <- req$PATH_INFO %||% "/"
    method <- toupper(req$REQUEST_METHOD %||% "GET")
    if (method == "GET" && path %in% c("/", "/index.html")) return(page(index_path))
    if (method == "GET" && path %in% c("/tracker", "/tracker/")) return(page(tracker_path))
    if (method == "GET" && path %in% names(activity_assets)) {
      asset <- file.path(activity_dir, activity_assets[[path]])
      if (!file.exists(asset)) return(lite_json(list(error = "Not found"), 404L))
      type <- switch(tools::file_ext(asset), html = "text/html", css = "text/css", js = "text/javascript")
      return(page(asset, type))
    }
    if (method == "GET" && path == "/healthz") return(lite_json(list(ok = TRUE)))
    if (!startsWith(path, "/api/")) return(lite_json(list(error = "Not found"), 404L))
    # State-changing calls must come from this page's own script.
    if (method == "POST" && !identical(req$HTTP_X_REQUESTED_WITH %||% "", "student-lite"))
      return(lite_json(list(error = "Bad request"), 400L))

    if (method == "POST" && path == "/api/login") {
      body <- read_body(req)
      username <- trimws(as.character(body$username %||% ""))
      password <- as.character(body$password %||% "")
      row <- if (nzchar(username)) q(
        "SELECT user_id, pw_hash, COALESCE(active,1) active, COALESCE(is_admin,0) is_admin, COALESCE(is_demo,0) is_demo
         FROM users WHERE LOWER(user_id)=LOWER(?);", list(username)) else data.frame()
      ok <- nrow(row) == 1L && nzchar(password) &&
        isTRUE(tryCatch(bcrypt::checkpw(password, row$pw_hash[1]), error = function(e) FALSE))
      if (!ok) { Sys.sleep(0.4); return(lite_json(list(error = "Incorrect username or password."), 401L)) }
      if (as.integer(row$active[1]) == 0L)
        return(lite_json(list(error = "This account has been archived. Contact your instructor."), 403L))
      if (as.integer(row$is_demo[1]) == 1L)
        return(lite_json(list(error = "Demo accounts use the main app."), 403L))
      # An instructor may sign in, for the tracker page. The student page and
      # its endpoints still accept students only.
      token <- hub$make_token()
      hub$store_token(token, row$user_id[1])
      return(lite_json(list(ok = TRUE), headers = list("Set-Cookie" = token_cookie(token))))
    }
    if (method == "POST" && path == "/api/logout") {
      # Signing out ends the shared session, here and in the Shiny app.
      if (nzchar(session_token(req))) suppressWarnings(rm(list = session_token(req), envir = seen_sessions))
      hub$delete_token(session_token(req))
      return(lite_json(list(ok = TRUE), headers = list("Set-Cookie" = clear_cookie)))
    }
    if (method == "GET" && path == "/api/config")
      return(lite_json(list(google = isTRUE(hub$GOOGLE_AUTH_ENABLED))))

    # "Has anything changed?" for the live pages, asked every second. It reads
    # SQLite's own change counters (the hub's db_change_stamp) and no table, so
    # a page fetches its full state only when the answer moves.
    if (method == "GET" && path == "/api/changed") {
      if (!signed_in_lately(session_token(req))) return(lite_json(list(error = "Sign in first."), 401L))
      return(list(status = 200L, headers = list("Content-Type" = "application/json; charset=utf-8", "Cache-Control" = "no-store"),
                  body = paste0('{"v":"', hub$db_change_stamp(), '"}')))
    }

    if (startsWith(path, "/api/tracker/")) {
      instructor <- session_instructor(req)
      if (is.null(instructor)) return(lite_json(list(error = "Sign in as an instructor first."), 401L))
      if (method == "GET" && path == "/api/tracker/classes")
        # "home" is the instructor's own course and section, offered first.
        return(lite_json(list(instructor = instructor$name, classes = class_list(instructor),
                              home = list(course = instructor$course, section = instructor$section))))
      body <- if (method == "POST") read_body(req) else NULL
      course <- as.character((if (method == "POST") body$course else query_value(req, "course")) %||% "")
      section <- as.character((if (method == "POST") body$section else query_value(req, "section")) %||% "")
      if (!nzchar(course) || !nzchar(section) || !may_run(instructor, course, section))
        return(lite_json(list(error = "You do not run that section."), 403L))
      context <- class_context(course, section)
      if (method == "GET" && path == "/api/tracker/state") {
        state_body <- hub$with_setting_context(context, tracker_state(course, section))
        etag <- paste0('"', digest::digest(state_body, algo = "md5"), '"')
        if (identical(req$HTTP_IF_NONE_MATCH %||% "", etag))
          return(list(status = 304L, headers = list("ETag" = etag, "Cache-Control" = "no-store"), body = ""))
        return(lite_json(state_body, headers = list("ETag" = etag)))
      }
      if (method == "POST" && path == "/api/tracker/act") {
        if (is.null(body)) return(lite_json(list(error = "Bad request"), 400L))
        result <- hub$with_setting_context(context, {
          done <- tracker_action(instructor, course, section, as.character(body$action %||% ""), body)
          c(done, list(state = tracker_state(course, section)))
        })
        return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
      }
      return(lite_json(list(error = "Not found"), 404L))
    }

    user <- session_user(req)
    if (is.null(user)) return(lite_json(list(error = "Sign in first."), 401L))
    if (method == "GET" && path == "/api/state") {
      body <- hub$with_setting_context(setting_context(user), state(user))
      etag <- paste0('"', digest::digest(body, algo = "md5"), '"')
      if (identical(req$HTTP_IF_NONE_MATCH %||% "", etag))
        return(list(status = 304L, headers = list("ETag" = etag, "Cache-Control" = "no-store"), body = ""))
      return(lite_json(body, headers = list("ETag" = etag)))
    }
    if (method == "GET" && path == "/api/account")
      return(lite_json(hub$with_setting_context(setting_context(user), account(user)), headers = list("Cache-Control" = "no-store")))
    if (method == "GET" && path == "/api/assignments")
      return(lite_json(hub$with_setting_context(setting_context(user), assignments(user))))
    if (method == "GET" && path == "/api/prices")
      return(lite_json(hub$with_setting_context(setting_context(user), prices(user))))
    if (method == "POST" && path == "/api/reveal") {
      body <- read_body(req)
      result <- hub$with_setting_context(setting_context(user), { done <- reveal_grade(user, body$import_id); c(done, list(account = account(user))) })
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "POST" && path == "/api/contribute") {
      body <- read_body(req)
      if (is.null(body)) return(lite_json(list(error = "Bad request"), 400L))
      result <- hub$with_setting_context(setting_context(user), { done <- contribute(user, body$exam, body$amount); c(done, list(questions = questions(user))) })
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "POST" && path == "/api/insurance") {
      body <- read_body(req)
      result <- hub$with_setting_context(setting_context(user), { done <- buy_pass(user, body$product_id); c(done, list(prices = prices(user))) })
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "POST" && path == "/api/extension-quote") {
      body <- read_body(req)
      result <- hub$with_setting_context(setting_context(user), extension_quote(user, body))
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "POST" && path %in% c("/api/extension", "/api/extension-refund")) {
      body <- read_body(req)
      result <- hub$with_setting_context(setting_context(user), {
        done <- if (path == "/api/extension") extension_buy(user, body) else extension_undo(user, body)
        c(done, list(prices = prices(user)))
      })
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "POST" && path == "/api/reweight-quote") {
      body <- read_body(req)
      result <- hub$with_setting_context(setting_context(user), reweight_quote(user, body))
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "POST" && path == "/api/reweight") {
      body <- read_body(req)
      result <- hub$with_setting_context(setting_context(user), { done <- reweight_buy(user, body); c(done, list(prices = prices(user))) })
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "GET" && path == "/api/reweight-optimize") {
      result <- hub$with_setting_context(setting_context(user), hub$best_reweight_revision(user$user_id, scope_key(user)))
      return(lite_json(result, headers = list("Cache-Control" = "no-store")))
    }
    if (method == "POST" && path == "/api/reweight-revision") {
      body <- read_body(req)
      if (is.null(body)) return(lite_json(list(error = "Bad request"), 400L))
      result <- hub$with_setting_context(setting_context(user), {
        outcome <- hub$reweight_revision_request(user$user_id, scope_key(user), body$id, body$from, body$to, body$level,
                                                 require_optimal = isTRUE(body$optimize))
        list(ok = identical(outcome$type, "message"), message = outcome$message, prices = prices(user))
      })
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "POST" && path == "/api/name") {
      body <- read_body(req)
      saved <- hub$set_display_name(user$user_id, if (is.character(body$name) && length(body$name) == 1L) substr(body$name, 1L, 120L) else "")
      return(lite_json(list(ok = isTRUE(saved$ok), message = saved$message, name = saved$name), if (isTRUE(saved$ok)) 200L else 409L))
    }
    # Review Quiz: the hub's shared rules (apps/_shared/review_quiz.R). `q` is
    # the student's own place when the quiz is self-paced.
    if (path %in% c("/api/quiz", "/api/quiz-answer", "/api/quiz-name")) {
      place <- function(x) { x <- suppressWarnings(as.integer(x %||% 1L)); if (length(x) == 1L && !is.na(x)) x else 1L }
      if (method == "GET" && path == "/api/quiz") {
        asked <- regmatches(req$QUERY_STRING %||% "", regexpr("(?<=q=)[0-9]{1,4}", req$QUERY_STRING %||% "", perl = TRUE))
        return(lite_json(hub$review_quiz_student_view(q, user$user_id, place(if (length(asked)) asked else 1L))))
      }
      if (method == "POST") {
        body <- read_body(req)
        done <- if (path == "/api/quiz-answer") hub$review_quiz_answer(q, hub$db_exec, user$user_id, body$answer, place(body$q))
                else hub$review_quiz_set_alias(hub$db_exec, user$user_id, if (is.character(body$name) && length(body$name) == 1L) substr(body$name, 1L, 60L) else "")
        return(lite_json(list(ok = isTRUE(done$ok), message = done$message, quiz = hub$review_quiz_student_view(q, user$user_id, place(body$q))),
                         if (isTRUE(done$ok)) 200L else 409L))
      }
    }
    if (method == "GET" && path == "/api/games") return(lite_json(games(user)))
    if (method == "POST" && path == "/api/price-war") {
      body <- read_body(req)
      result <- c(paired_move(user, body$action), list(games = games(user)))
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "POST" && path %in% c("/api/bonus-pot", "/api/prisoners-dilemma")) {
      body <- read_body(req)
      if (is.null(body) || !is.list(body)) return(lite_json(list(error = "Bad request"), 400L))
      result <- if (identical(path, "/api/bonus-pot"))
        hub$bonus_save_choice(hub$main_con(), text_or(user$course, ""), text_or(user$section, ""),
                              user$user_id, user$display_name, body$round, body$contribution, body$club,
                              scope = scope_key(user))
      else paired_move(user, body$action, "prisoners_dilemma", body$round)
      result$games <- games(user)
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "POST" && path == "/api/risk-insurance") {
      body <- read_body(req)
      if (is.null(body) || !is.list(body)) return(lite_json(list(error = "Bad request"), 400L))
      result <- c(risk_move(user, body), list(games = games(user)))
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    if (method == "GET" && path == "/api/questions")
      return(lite_json(hub$with_setting_context(setting_context(user), questions(user))))
    if (method == "POST" && path == "/api/bids") {
      body <- read_body(req)
      if (is.null(body) || !is.list(body$bids)) return(lite_json(list(error = "Bad request"), 400L))
      result <- hub$with_setting_context(setting_context(user), {
        saved <- save_bids(user, body$bids)
        c(saved, list(state = state(user)))
      })
      return(lite_json(result, if (isTRUE(result$ok)) 200L else 409L))
    }
    lite_json(list(error = "Not found"), 404L)
  }
  list(call = function(req) tryCatch(handle(req), error = function(e) {
    message("student-lite error: ", conditionMessage(e))
    lite_json(list(error = "Something went wrong."), 500L)
  }))
}

if (identical(environment(), globalenv()) && !interactive() && !nzchar(Sys.getenv("LITE_NO_SERVE", ""))) {
  port <- suppressWarnings(as.integer(Sys.getenv("LITE_PORT", "8090")))
  host <- Sys.getenv("LITE_HOST", "0.0.0.0")
  app <- lite_new_app(lite_load_hub(), secure_cookie = identical(Sys.getenv("LITE_SECURE_COOKIE", "0"), "1"))
  message(sprintf("Student Lite listening on %s:%d", host, port))
  httpuv::runServer(host, port, app)
}
