suppressPackageStartupMessages({
  library(testthat)
  library(DBI)
  library(RSQLite)
  library(shiny)
})

app_file <- if (file.exists("apps/class-job-market/app.R")) {
  "apps/class-job-market/app.R"
} else {
  "/srv/shiny-server/class-job-market/app.R"
}

test_that("instructor grading surfaces show the team's submitted policy work", {
  old_connect <- Sys.getenv("CONNECT_CONTENT_DIR", unset=NA_character_)
  old_demo <- Sys.getenv("DEMO_MODE", unset=NA_character_)
  old_admin_emails <- Sys.getenv("ADMIN_EMAILS", unset=NA_character_)
  fixture_dir <- tempfile("policy-submission-review-")
  dir.create(file.path(fixture_dir, "data"), recursive=TRUE)
  Sys.setenv(CONNECT_CONTENT_DIR=fixture_dir)
  Sys.unsetenv("DEMO_MODE")
  Sys.unsetenv("ADMIN_EMAILS")
  on.exit({
    if (is.na(old_connect)) Sys.unsetenv("CONNECT_CONTENT_DIR") else
      Sys.setenv(CONNECT_CONTENT_DIR=old_connect)
    if (is.na(old_demo)) Sys.unsetenv("DEMO_MODE") else
      Sys.setenv(DEMO_MODE=old_demo)
    if (is.na(old_admin_emails)) Sys.unsetenv("ADMIN_EMAILS") else
      Sys.setenv(ADMIN_EMAILS=old_admin_emails)
    unlink(fixture_dir, recursive=TRUE, force=TRUE)
  }, add=TRUE)

  app <- new.env(parent=globalenv())
  suppressWarnings(source(app_file, local=app))
  policy_brief_fixture <- new.env(parent=emptyenv())
  app$assignment_review_configured <- function() TRUE
  app$assignment_policy_brief <- function(scope, upload=NULL, upload_id=NULL, file=NULL, receipt=NULL) {
    expect_identical(scope$term, "2026-fall")
    expect_identical(scope$course, "ECON 342")
    expect_identical(scope$team, "Review Team")
    if (!is.null(upload)) {
      expect_identical(scope$uploader, "review-alice")
      expect_match(upload_id, "^[a-f0-9]{64}$")
      policy_brief_fixture$submission <- list(filename=upload$name, receipt=strrep("a", 64),
                                submittedAt="2026-12-07T15:00:00.000Z",
                                driveFolderId="review-drive-folder")
      policy_brief_fixture$pdf <- readBin(upload$datapath, "raw", n=upload$size)
    }
    if (!is.null(file)) return(writeBin(policy_brief_fixture$pdf, file))
    policy_brief_fixture$submission
  }
  on.exit(suppressWarnings(try(
    if (!is.null(app$conn) && DBI::dbIsValid(app$conn)) DBI::dbDisconnect(app$conn),
    silent=TRUE)), add=TRUE)

  for (uid in c("review-alice", "review-bob")) {
    app$db_exec(
      "INSERT INTO users(user_id,display_name,is_admin,course,section,active,is_demo)
       VALUES(?,?,0,'ECON 342','A',1,0);",
      list(uid, tools::toTitleCase(sub("review-", "", uid))))
    app$upsert_policy_group_assignment(
      uid, "Review Team", "2026-12-01", "Family policy",
      policy_topic="Child tax credits",
      policy_question="How should the child tax credit balance poverty reduction and work incentives?")
  }
  app$db_exec(
    "INSERT INTO policy_progress_reports(
       course,policy_team,feedback,why_matters,diagnosis,revision_plan,uncertainty,
       status,submitted_at,updated_by
     ) VALUES('ECON 342','Review Team',?,?,?,?,?,'submitted',CURRENT_TIMESTAMP,'review-alice');",
    list("Clarify the target population.",
         "Eligibility changes the policy incidence.",
         "Our evidence does not separate short- and long-run labor supply.",
         "Add subgroup estimates and compare two phase-out designs.",
         "Take-up under automatic enrollment remains uncertain."))

  progress_responses <- c(
    "How should the child tax credit balance poverty reduction and work incentives?",
    "Clarify the target population.",
    "Eligibility changes the policy incidence.",
    "Our evidence does not separate short- and long-run labor supply.",
    "Add subgroup estimates and compare two phase-out designs.",
    "Take-up under automatic enrollment remains uncertain."
  )

  pdf_file <- file.path(fixture_dir, "final.pdf")
  grDevices::pdf(pdf_file)
  graphics::plot.new()
  grDevices::dev.off()
  shiny::testServer(app$server, {
    rv$authed <- TRUE
    rv$user_id <- "review-alice"
    rv$course <- rv$active_course <- "ECON 342"
    rv$section <- rv$active_sections <- "A"
    session$setInputs(arc_tabs="Policy Brief")
    expect_match(output$policy_brief_tab$html, "Submit PDF", fixed=TRUE)
    expect_match(output$policy_student_brief_status$html, "No final brief PDF", fixed=TRUE)
    session$setInputs(final_policy_brief_file=data.frame(
      name="final.txt", size=file.info(pdf_file)$size, datapath=pdf_file))
    session$setInputs(submit_policy_brief_btn=1)
    expect_null(policy_brief_fixture$submission)
    session$setInputs(final_policy_brief_file=data.frame(
      name="Team Final.pdf", size=file.info(pdf_file)$size, datapath=pdf_file))
    session$setInputs(submit_policy_brief_btn=2)
    expect_match(output$policy_student_brief_status$html, "Team Final.pdf", fixed=TRUE)
    expect_no_match(output$policy_student_brief_status$html, "drive.google.com", fixed=TRUE)
    expect_identical(readBin(output$policy_student_brief_pdf, "raw", n=file.info(pdf_file)$size),
                     policy_brief_fixture$pdf)
    rv$user_id <- "review-bob"
    session$flushReact()
    expect_match(output$policy_student_brief_status$html, "Team Final.pdf", fixed=TRUE)
    rv$impersonating <- TRUE
    session$setInputs(submit_policy_brief_btn=3)
    expect_match(output$policy_student_brief_status$html, "unavailable", fixed=TRUE)
  })

  shiny::testServer(app$server, {
    rv$authed <- TRUE
    rv$is_admin <- TRUE
    rv$impersonating <- FALSE
    rv$user_id <- "review-admin"
    rv$admin_role <- "super_admin"
    rv$active_course <- "ECON 342"
    rv$active_sections <- "A"

    session$setInputs(
      config_action="policy_rubrics",
      policy_rubric_team="Review Team",
      policy_rubric_component="progress"
    )
    session$flushReact()
    grader_html <- paste(as.character(output$config_panel), collapse="")
    expect_true(all(vapply(progress_responses[-1], grepl, logical(1),
                           x=grader_html, fixed=TRUE)))
    expect_true(grepl("Alice, Bob", grader_html, fixed=TRUE))
    expect_false(grepl(progress_responses[1], grader_html, fixed=TRUE))

    session$setInputs(policy_admin_team="Review Team")
    session$flushReact()
    review_html <- paste(as.character(output$policy_brief_tab), collapse="")
    expect_true(all(vapply(progress_responses, grepl, logical(1),
                           x=review_html, fixed=TRUE)))
    expect_true(grepl("Grade submissions and provide feedback under Settings",
                      review_html, fixed=TRUE))
    expect_false(grepl("policy_topic_status", review_html, fixed=TRUE))
    expect_false(grepl("save_policy_topic_review_btn", review_html, fixed=TRUE))
    expect_match(output$policy_review_brief_status$html, "Team Final.pdf", fixed=TRUE)

    session$setInputs(policy_rubric_component="question")
    session$flushReact()
    question_html <- paste(as.character(output$config_panel), collapse="")
    expect_true(grepl("Child tax credits", question_html, fixed=TRUE))
    expect_true(grepl(progress_responses[1], question_html, fixed=TRUE))
    expect_true(grepl("policy_grader_topic_note", question_html, fixed=TRUE))
    expect_true(grepl("Alice, Bob", question_html, fixed=TRUE))
    expect_false(grepl(progress_responses[2], question_html, fixed=TRUE))

    session$setInputs(
      policy_grader_topic_status="needs_revision",
      policy_grader_topic_note="Narrow the population and implementation margin.",
      save_policy_grader_question_btn=1
    )
    session$flushReact()
    saved_review <- db_query(
      "SELECT DISTINCT topic_status,topic_note FROM policy_group_assignments
       WHERE policy_team='Review Team';")
    expect_equal(saved_review$topic_status, "needs_revision")
    expect_equal(saved_review$topic_note,
                 "Narrow the population and implementation margin.")

    session$setInputs(policy_rubric_component="presentation")
    session$flushReact()
    presentation_html <- paste(as.character(output$config_panel), collapse="")
    expect_true(grepl(progress_responses[1], presentation_html, fixed=TRUE))
    expect_true(grepl("delivered live", presentation_html, fixed=TRUE))

    session$setInputs(policy_rubric_component="brief")
    session$flushReact()
    brief_html <- paste(as.character(output$config_panel), collapse="")
    expect_match(brief_html, "Written policy brief", fixed=TRUE)
    expect_match(output$policy_grader_brief_status$html, "Open team folder in Google Drive", fixed=TRUE)
    expect_identical(readBin(output$policy_grader_brief_pdf, "raw", n=file.info(pdf_file)$size),
                     policy_brief_fixture$pdf)
    rv$active_sections <- character(0)
    session$flushReact()
    expect_match(output$policy_grader_brief_status$html, "unavailable", fixed=TRUE)
  })
})

cat("policy submission review regression passed\n")
