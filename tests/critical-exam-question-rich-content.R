#!/usr/bin/env Rscript
# Rich tables/graphs are imported through the existing Candidate Question Fund.
# Answers and rubrics stay off the student reveal UI.
suppressPackageStartupMessages({ library(DBI); library(RSQLite); library(jsonlite) })
app_path <- if (file.exists("apps/class-job-market/app.R")) "apps/class-job-market/app.R" else "/srv/shiny-server/class-job-market/app.R"
scratch <- tempfile("rich-exam-questions-")
dir.create(file.path(scratch, "data"), recursive = TRUE)
old_content <- Sys.getenv("CONNECT_CONTENT_DIR", unset = NA_character_)
Sys.setenv(CONNECT_CONTENT_DIR = scratch)
on.exit({
  if (is.na(old_content)) Sys.unsetenv("CONNECT_CONTENT_DIR") else Sys.setenv(CONNECT_CONTENT_DIR = old_content)
  unlink(scratch, recursive = TRUE)
}, add = TRUE)
app <- new.env(parent = globalenv())
source(app_path, local = app)

for (tbl in c("flex_question_contributions", "flex_question_scope_state",
              "flex_questions", "user_environments", "gradebook_item_names",
              "gradebook_categories", "section_scope_memberships"))
  app$db_exec(sprintf("DELETE FROM %s;", tbl))
app$db_exec("DELETE FROM users;")
app$db_exec("INSERT INTO users(user_id,display_name,is_admin,course,section,active,is_demo) VALUES
             ('prof@test.edu','Professor',1,'ECON 101','01',1,0),
             ('student@test.edu','Student',0,'ECON 101','01',1,0);")
app$db_exec("INSERT INTO user_environments(user_id,course,section) VALUES
             ('prof@test.edu','ECON 101','01'),('student@test.edu','ECON 101','01');")
app$db_exec("INSERT INTO gradebook_categories(name,weight,item_count,item_prefix,max_points,source,display_order,course)
             VALUES('Exams',100,1,'Exam',100,'manual',1,'ECON 101');")
category_id <- app$db_query("SELECT MAX(id) id FROM gradebook_categories;")$id[1]
app$db_exec("INSERT INTO gradebook_item_names(category_id,item_index,item_name) VALUES(?,1,'Final');",
            list(category_id))

bundle <- file.path(scratch, "bundle")
dir.create(file.path(bundle, "assets"), recursive = TRUE)
public <- list(
  schema_version = 1, bank_id = "rich-fixture-v1", title = "Rich fixture",
  response_limit_sentences = 2, default_points = 10,
  questions = list(
    list(id = "q1", order = 1, tier = "application_analysis",
         topics = list("tax incidence"),
         prompt_markdown = "Use the table’s evidence.",
         exhibit = list(type = "table", caption = "Incidence evidence",
                        columns = list("Side", "Change"),
                        rows = list(list("Buyers", "$2"), list("Sellers", "$2")),
                        notes = "Read price changes, not statutory remittance.")),
    list(id = "q2", order = 2, tier = "synthesis_evaluation",
         topics = list("insurance"),
         prompt_markdown = "Use the graph and answer true, false, or uncertain.",
         exhibit = list(type = "image", src = "assets/evidence.svg",
                        alt = "A simple evidence line rising from left to right.",
                        caption = "Insurance evidence"))
  )
)
answers <- list(
  schema_version = 1, bank_id = "rich-fixture-v1", title = "Rich fixture",
  scoring_scale = list("10" = "Full"),
  answers = list(
    list(id = "q1", model_answer = "SECRET TABLE ANSWER",
         rubric = list(full_credit = "Full table logic", partial_credit = "Some table logic",
                       no_credit = "No table logic")),
    list(id = "q2", model_answer = "SECRET GRAPH ANSWER",
         rubric = list(full_credit = "Full graph logic", partial_credit = "Some graph logic",
                       no_credit = "No graph logic"))
  )
)
write_json(public, file.path(bundle, "exam-question-bank.public.json"),
           auto_unbox = TRUE, pretty = TRUE)
write_json(answers, file.path(bundle, "exam-question-bank.answers.json"),
           auto_unbox = TRUE, pretty = TRUE)
writeLines(c(
  '<svg xmlns="http://www.w3.org/2000/svg" width="300" height="160" viewBox="0 0 300 160">',
  '<title>Evidence line</title><line x1="20" y1="140" x2="280" y2="20" stroke="black"/></svg>'
), file.path(bundle, "assets", "evidence.svg"), useBytes = TRUE)
manifest <- list(
  schema_version = 1, bank_id = "rich-fixture-v1", algorithm = "sha256",
  files = setNames(list(
    app$exam_question_sha256(file.path(bundle, "exam-question-bank.public.json")),
    app$exam_question_sha256(file.path(bundle, "exam-question-bank.answers.json"))
  ), c("exam-question-bank.public.json", "exam-question-bank.answers.json"))
)
write_json(manifest, file.path(bundle, "exam-question-bank.manifest.json"),
           auto_unbox = TRUE, pretty = TRUE)
zip_path <- file.path(scratch, "rich-fixture.zip")
old_wd <- getwd()
setwd(bundle)
utils::zip(zip_path, c("exam-question-bank.public.json",
                       "exam-question-bank.answers.json",
                       "exam-question-bank.manifest.json", "assets"), flags = "-rq")
setwd(old_wd)

as_user <- function(rv, session, admin = FALSE) {
  rv$authed <- TRUE
  rv$user_id <- if (admin) "prof@test.edu" else "student@test.edu"
  rv$name <- if (admin) "Professor" else "Student"
  rv$is_admin <- admin
  rv$admin_role <- if (admin) "super_admin" else ""
  rv$course <- "ECON 101"
  rv$section <- "01"
  rv$active_course <- "ECON 101"
  rv$active_section <- "01"
  rv$active_sections <- "01"
  rv$impersonating <- FALSE
  session$setInputs(arc_tabs = "Spend")
  session$flushReact()
}

shiny::testServer(app$server, {
  as_user(rv, session, TRUE)
  session$setInputs(
    upload_flex_questions = list(name = "rich-fixture.zip", datapath = zip_path),
    upload_fq_exam = "final", upload_fq_section = "",
    fq_activate_upload = FALSE,
    upload_flex_questions_btn = 1L
  )
  session$flushReact()
  imported <- app$db_query(
    "SELECT question_text,active,exam_item_key,exhibit_json,model_answer,rubric_json,
            bank_id,bank_question_id,tier
     FROM flex_questions ORDER BY order_index;")
  stopifnot(
    nrow(imported) == 2L,
    identical(imported$active, c(0L, 0L)),
    identical(imported$exam_item_key, c("final", "final")),
    identical(imported$bank_question_id, c("q1", "q2")),
    all(imported$bank_id == "rich-fixture-v1"),
    grepl('"type":"table"', imported$exhibit_json[1], fixed = TRUE),
    grepl("data:image/svg+xml;base64,", imported$exhibit_json[2], fixed = TRUE),
    identical(imported$model_answer, c("SECRET TABLE ANSWER", "SECRET GRAPH ANSWER"))
  )
  # Inactive imports are reviewable but absent from the student funding queue.
  stopifnot(nrow(flex_question_state()$questions) == 0L)
  session$setInputs(flex_exam_batch_tag = "Final", activate_flex_exam_batch_btn = 1L)
  session$flushReact()
  stopifnot(all(app$db_query("SELECT active FROM flex_questions ORDER BY id;")$active == 1L))
})

ids <- app$db_query("SELECT id FROM flex_questions ORDER BY order_index;")$id
for (id in ids)
  app$db_exec("INSERT INTO flex_question_scope_state(question_id,scope_key,unlock_cost,unlocked_at)
               VALUES(?,'econ 101::01',1,CURRENT_TIMESTAMP);", list(id))

shiny::testServer(app$server, {
  as_user(rv, session, FALSE)
  rv$flex_ver <- rv$flex_ver + 1L
  session$flushReact()
  html <- as.character(output$spend_form)
  stopifnot(
    grepl("Use the table", html, fixed = TRUE),
    grepl("Incidence evidence", html, fixed = TRUE),
    grepl("data:image/svg+xml;base64,", html, fixed = TRUE),
    grepl("Insurance evidence", html, fixed = TRUE),
    !grepl("SECRET TABLE ANSWER", html, fixed = TRUE),
    !grepl("SECRET GRAPH ANSWER", html, fixed = TRUE),
    !grepl("Full table logic", html, fixed = TRUE)
  )
})

admin_key <- as.character(app$flex_question_rubric_ui(
  "SECRET TABLE ANSWER",
  app$db_query("SELECT rubric_json FROM flex_questions WHERE bank_question_id='q1';")$rubric_json[1]))
stopifnot(grepl("SECRET TABLE ANSWER", admin_key, fixed = TRUE),
          grepl("Full table logic", admin_key, fixed = TRUE))

# A replacement removes inactive duplicates too, within the uploaded scope.
app$db_exec("INSERT INTO flex_questions(question_text,course,exam_tag,exam_item_key,section,order_index,active) VALUES
 ('Old inactive','ECON 101','Final','final',NULL,3,0),
 ('Section only','ECON 101','Final','final','02',4,1),
 ('Another exam','ECON 101','Midterm','midterm',NULL,5,1),
 ('Another course','ECON 202','Final','final',NULL,6,1);")
app$db_exec("UPDATE flex_questions SET bank_id='old-bank-v1' WHERE question_text='Another exam';")
replacement <- file.path(scratch, "replacement.csv")
write.csv(data.frame(question_text=c("Replacement A", "Replacement B", "Replacement C")), replacement, row.names=FALSE)
shiny::testServer(app$server, {
  as_user(rv, session, TRUE)
  session$setInputs(config_action="flex_questions")
  panel_html <- as.character(output$config_panel$html)
  stopifnot(grepl("Append questions", panel_html, fixed=TRUE),
            grepl("Replace all questions", panel_html, fixed=TRUE),
            grepl("confirm(", panel_html, fixed=TRUE),
            regexpr("Replace all questions", panel_html, fixed=TRUE) <
              regexpr("Price Schedule", panel_html, fixed=TRUE))
  # Only protected rows match "Final / Every section" at this point once the
  # unused fixture row is moved out of that scope. Replace must never append.
  app$db_exec("UPDATE flex_questions SET section='02' WHERE question_text='Old inactive';")
  protected_only <- app$db_query("SELECT * FROM flex_questions ORDER BY id;")
  session$setInputs(upload_flex_questions=list(name="replacement.csv", datapath=replacement),
    upload_fq_exam="final", fq_activate_upload=FALSE, replace_flex_questions_btn=1L)
  stopifnot(identical(app$db_query("SELECT * FROM flex_questions ORDER BY id;"), protected_only))
  app$db_exec("UPDATE flex_questions SET section=NULL WHERE question_text='Old inactive';")
  old_file <- file.path(scratch, "old.csv")
  write.csv(data.frame(question_text="First upload with this filename"), old_file, row.names=FALSE)
  session$setInputs(upload_flex_questions=list(name="replacement.csv", datapath=old_file),
    upload_fq_exam="final", fq_activate_upload=FALSE, upload_flex_questions_btn=1L)
  before_replace <- app$db_query("SELECT * FROM flex_questions ORDER BY id;")
  old_version <- before_replace$upload_version[before_replace$question_text == "First upload with this filename"]
  versions_html <- as.character(output$config_panel$html)
  stopifnot(length(old_version) == 1L, grepl("replacement.csv", old_version, fixed=TRUE),
            all(is.na(before_replace$archived_at)),
            grepl("Bank old-bank-v1", versions_html, fixed=TRUE),
            grepl("Added ", versions_html, fixed=TRUE))

  session$setInputs(upload_flex_questions=list(name="replacement.csv", datapath=replacement))
  app$db_exec("CREATE TRIGGER reject_replacement BEFORE INSERT ON flex_questions
    WHEN NEW.question_text='Replacement B' BEGIN SELECT RAISE(ABORT,'fixture failure'); END;")
  session$setInputs(replace_flex_questions_btn=2L)
  stopifnot(identical(app$db_query("SELECT * FROM flex_questions ORDER BY id;"), before_replace))
  app$db_exec("DROP TRIGGER reject_replacement;")
  session$setInputs(replace_flex_questions_btn=3L)
  archived <- app$db_query("SELECT question_text,upload_version FROM flex_questions WHERE archived_at IS NOT NULL ORDER BY id;")
  stopifnot(identical(archived$question_text, c("Old inactive", "First upload with this filename")),
            identical(archived$upload_version[2], old_version))
  added <- app$db_query("SELECT id, upload_version FROM flex_questions WHERE question_text LIKE 'Replacement %' ORDER BY order_index;")
  new_ids <- as.character(added$id)
  new_version <- unique(added$upload_version)
  stopifnot(length(new_ids) == 3L, length(new_version) == 1L, !identical(new_version, old_version),
            grepl("replacement.csv", new_version, fixed=TRUE))
  session$setInputs(fq_version_filter=new_version)
  session$setInputs(fq_compact=FALSE)
  table_html <- paste(as.character(output$flex_questions_table), collapse=" ")
  stopifnot(grepl(sprintf('aria-label="Select question %s"', new_ids[1]), table_html, fixed=TRUE),
            grepl(sprintf('aria-label="Skip question %s"', new_ids[1]), table_html, fixed=TRUE),
            grepl(sprintf('name="fq_pick_%s"', new_ids[1]), table_html, fixed=TRUE),
            grepl(new_version, table_html, fixed=TRUE),
            !grepl("Another exam", table_html, fixed=TRUE),
            !grepl("Use the table", table_html, fixed=TRUE))
  session$setInputs(flex_exam_batch_tag="Final", fq_selected=new_ids[c(3,1)], fq_manage_action="reorder")
  stopifnot(identical(as.character(app$db_query("SELECT id FROM flex_questions WHERE question_text LIKE 'Replacement %' ORDER BY order_index;")$id), new_ids[c(3,1,2)]))
  outside_id <- before_replace$id[before_replace$question_text == "Another exam"]
  session$setInputs(fq_selected=c(new_ids[1], outside_id), fq_manage_action="deactivate")
  stopifnot(app$db_query("SELECT active FROM flex_questions WHERE id=?;", list(outside_id))$active == 1L)
  session$setInputs(fq_selected=new_ids, fq_manage_action="activate")
  session$setInputs(fq_selected=new_ids[1:2], fq_manage_action="deactivate")
  stopifnot(identical(app$db_query("SELECT active FROM flex_questions WHERE question_text LIKE 'Replacement %' ORDER BY id;")$active, c(0L,0L,1L)))
  session$setInputs(fq_selected=c(new_ids[1:2], ids[1]), fq_manage_action="remove")
  session$setInputs(activate_flex_exam_batch_btn=1L)
  stopifnot(!any(flex_question_state()$questions$id %in% as.integer(new_ids[1:2])),
            all(ids %in% flex_question_state()$unlocked$id))
  session$setInputs(fq_version_filter="")
  session$setInputs(fq_row_action=list(id=ids[1], action="remove"))
  stopifnot(!ids[1] %in% flex_question_state()$questions$id,
            ids[2] %in% flex_question_state()$unlocked$id,
            !is.na(app$db_query("SELECT unlocked_at FROM flex_question_scope_state WHERE question_id=?;", list(ids[1]))$unlocked_at))
  session$setInputs(fq_show_archive=TRUE)
  stopifnot(grepl("Add selected back to queue", output$flex_question_actions$html, fixed=TRUE))
  session$setInputs(fq_selected=new_ids[1:2], fq_manage_action="add_back")
  stopifnot(identical(app$db_query("SELECT active FROM flex_questions WHERE question_text LIKE 'Replacement %' AND archived_at IS NULL ORDER BY id;")$active, c(1L,1L,1L)))
})

cat("critical exam question rich content and management: PASS\n")
