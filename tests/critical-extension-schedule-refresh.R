#!/usr/bin/env Rscript
# Worker schedules are authoritative for extension-product dates. A submission
# product uses dueAt; its corrections product uses gradingDueAt.
`%||%` <- function(a, b) if (is.null(a) || !length(a) || (is.atomic(a) && length(a) == 1L && is.na(a))) b else a

app_path <- if (file.exists("apps/class-job-market/app.R")) {
  "apps/class-job-market/app.R"
} else "/srv/shiny-server/class-job-market/app.R"
expressions <- parse(app_path)
helpers <- new.env(parent=globalenv())
needed <- c("worker_schedule_date", "problem_set_schedule_updates")
for (expr in expressions) {
  if (is.call(expr) && identical(expr[[1]], as.name("<-")) && is.symbol(expr[[2]]) &&
      as.character(expr[[2]]) %in% needed) eval(expr, helpers)
}
stopifnot(setequal(ls(helpers), needed))

products <- data.frame(
  id=c(7L,8L,9L,10L,11L),
  cloudflare_assignment_id=c("econ342-2026-ps04","econ342-2026-ps04",
                             "econ342-2026-ps05","econ342-2026-ps05","unmapped"),
  extension_target=c("submission","self_grading","submission","self_grading","submission"),
  original_deadline=c("", "", "2026-11-17 21:00:00", "2026-11-20 22:00:00", ""),
  solutions_posted_at=c("", "", "2026-11-18 13:00:00", "", ""),
  stringsAsFactors=FALSE
)
schedules <- data.frame(
  assignment_id=c("econ342-2026-ps04","econ342-2026-ps05"),
  due_at=c("2026-11-03T22:00:00.000Z","2026-11-17T22:00:00.000Z"),
  solutions_at=c("2026-11-04T14:00:00.000Z","2026-11-18T14:00:00.000Z"),
  grading_due_at=c("2026-11-06T22:00:00.000Z","2026-11-20T22:00:00.000Z"),
  stringsAsFactors=FALSE
)
updates <- helpers$problem_set_schedule_updates(products, schedules)
stopifnot(nrow(updates) == 4L, !any(updates$id == 11L),
          updates$original_deadline[updates$id == 7L] == "2026-11-03",
          updates$original_deadline[updates$id == 8L] == "2026-11-06",
          updates$original_deadline[updates$id == 9L] == "2026-11-17 22:00:00",
          updates$original_deadline[updates$id == 10L] == "2026-11-20 22:00:00",
          updates$solutions_posted_at[updates$id == 9L] == "2026-11-18 14:00:00",
          updates$solutions_posted_at[updates$id == 8L] == "2026-11-04")
cat("critical extension schedule refresh: OK\n")

testthat::test_that("each extension product opens and saves through the instructor editor", {
  fixture_dir <- tempfile("extension-editor-")
  dir.create(file.path(fixture_dir, "data"), recursive=TRUE)
  withr::local_envvar(c(CONNECT_CONTENT_DIR=fixture_dir, DEMO_MODE=NA, ADMIN_EMAILS=NA))
  on.exit(unlink(fixture_dir, recursive=TRUE), add=TRUE)
  app <- new.env(parent=globalenv())
  suppressWarnings(source(app_path, local=app))
  on.exit(if (!is.null(app$conn) && DBI::dbIsValid(app$conn)) DBI::dbDisconnect(app$conn), add=TRUE)
  modal_capture <- new.env(parent=emptyenv())
  app$showModal <- function(ui) modal_capture$html <- as.character(ui)
  app$db_exec("INSERT INTO problem_sets(name,original_deadline,solutions_posted_at,active)
               VALUES ('Imported extension',NULL,NULL,1);")
  products <- app$db_query("SELECT id,name,active,original_deadline,solutions_posted_at FROM problem_sets ORDER BY id;")

  shiny::testServer(app$server, {
    rv$authed <- TRUE
    rv$is_admin <- TRUE
    rv$impersonating <- FALSE
    rv$user_id <- "extension-reviewer"
    rv$admin_role <- "super_admin"
    session$flushReact()
    for (i in seq_len(nrow(products))) {
      product <- products[i, ]
      modal_capture$html <- NULL
      session$setInputs(edit_problem_set_btn=product$id)
      testthat::expect_match(modal_capture$html, "Available for extension purchases", fixed=TRUE)
      testthat::expect_match(modal_capture$html, product$name, fixed=TRUE)
      testthat::expect_match(modal_capture$html, "save_problem_set_btn", fixed=TRUE)
    }
    corrections <- products[products$name == "PS6 corrections", ]
    session$setInputs(edit_problem_set_btn=corrections$id)
    session$setInputs(edit_ps_name=corrections$name, edit_ps_active=FALSE,
                      edit_ps_cloudflare_id="econ342-2026-ps06", edit_ps_extension_target="self_grading",
                      edit_ps_deadline=as.Date("2026-12-11"), edit_ps_solutions=as.Date("2026-12-07"))
    session$setInputs(save_problem_set_btn=1L)
    saved <- db_query("SELECT active, original_deadline, solutions_posted_at
                       FROM problem_sets WHERE id=?;", list(corrections$id))
    testthat::expect_equal(saved$active, 0L)
    testthat::expect_equal(saved$original_deadline, "2026-12-11 22:00:00")
    testthat::expect_equal(saved$solutions_posted_at, "2026-12-07 16:05:00")
    submission <- db_query("SELECT active FROM problem_sets WHERE name='PS6';")
    testthat::expect_equal(submission$active, 1L)
  })
})
