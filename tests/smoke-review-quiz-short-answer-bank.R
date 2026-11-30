#!/usr/bin/env Rscript
# Usage (from shiny-apps/): Rscript tests/smoke-review-quiz-short-answer-bank.R

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(shiny)
})

`%||%` <- function(a, b) if (is.null(a) || !length(a) || is.na(a[1])) b else a
source("apps/review-quiz/short_answer_bank.R")

root <- tempfile("review-quiz-short-answer-")
dir.create(root, recursive = TRUE)
on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
bundle_dir <- file.path(root, "bundle")
dir.create(file.path(bundle_dir, "assets"), recursive = TRUE)

svg_path <- file.path(bundle_dir, "assets", "supply-demand.svg")
writeLines(c(
  '<svg xmlns="http://www.w3.org/2000/svg" width="320" height="180" viewBox="0 0 320 180">',
  '<title>Supply and demand</title><line x1="20" y1="150" x2="290" y2="30" stroke="black"/>',
  '<line x1="20" y1="30" x2="290" y2="150" stroke="black"/></svg>'
), svg_path)

public <- list(
  schema_version = 1L,
  bank_id = "smoke-short-answer-v1",
  title = "Short-answer smoke bank",
  response_limit_sentences = 2L,
  default_points = 10L,
  questions = list(
    list(id = "sa01", order = 1L, tier = "application_analysis",
         topics = list("taxes"), prompt_markdown = "Read the table and report the total rate.",
         exhibit = list(type = "table", caption = "Marginal rates",
                        columns = list("Component", "Rate"),
                        rows = list(list("Tax", "10%"), list("Benefit withdrawal", "20%")),
                        notes = "Add the two rates.")),
    list(id = "sa02", order = 2L, tier = "synthesis_evaluation",
         topics = list("incidence"), prompt_markdown = "Use the graph to identify the less elastic side.",
         exhibit = list(type = "image", src = "assets/supply-demand.svg",
                        alt = "Crossing supply and demand curves.", caption = "Supply and demand"))
  )
)
answers <- list(
  schema_version = 1L,
  bank_id = public$bank_id,
  title = public$title,
  response_limit_sentences = 2L,
  default_points = 10L,
  scoring_scale = list(
    `10` = "Complete",
    `8-9` = "Correct with a minor error",
    `5-7` = "Partial knowledge",
    `2-4` = "Major error",
    `0-1` = "No demonstrated knowledge"
  ),
  answers = list(
    list(id = "sa01", model_answer = "The total rate is 30%.",
         rubric = list(full_credit = "Reports 30% and adds both rates.",
                       partial_credit = "Uses the right setup with an arithmetic error.",
                       no_credit = "Does not combine the rates.")),
    list(id = "sa02", model_answer = "The steeper curve is less elastic.",
         rubric = list(full_credit = "Identifies the steeper curve and links slope to elasticity.",
                       partial_credit = "Identifies the curve without explaining why.",
                       no_credit = "Identifies the flatter curve."))
  )
)

public_path <- file.path(bundle_dir, "short-answer-bank.public.json")
answers_path <- file.path(bundle_dir, "short-answer-bank.answers.json")
manifest_path <- file.path(bundle_dir, "short-answer-bank.manifest.json")
jsonlite::write_json(public, public_path, auto_unbox = TRUE, pretty = TRUE)
jsonlite::write_json(answers, answers_path, auto_unbox = TRUE, pretty = TRUE)
manifest <- list(
  schema_version = 1L,
  bank_id = public$bank_id,
  algorithm = "sha256",
  files = list(
    `short-answer-bank.public.json` = short_answer_sha256(public_path),
    `short-answer-bank.answers.json` = short_answer_sha256(answers_path)
  )
)
jsonlite::write_json(manifest, manifest_path, auto_unbox = TRUE, pretty = TRUE)

make_zip <- function(path) {
  old <- setwd(bundle_dir)
  on.exit(setwd(old))
  utils::zip(path, c("short-answer-bank.public.json", "short-answer-bank.answers.json",
                     "short-answer-bank.manifest.json", "assets"), flags = "-rq")
}

zip_path <- file.path(root, "bank.zip")
make_zip(zip_path)
bundle <- short_answer_parse_bundle(zip_path)
stopifnot(bundle$question_count == 2L,
          bundle$exhibit_counts[["table"]] == 1L,
          bundle$exhibit_counts[["image"]] == 1L)

answer_map <- setNames(bundle$answers$answers, vapply(bundle$answers$answers, `[[`, character(1), "id"))
question <- bundle$public$questions[[1]]
question$answer_key <- answer_map[[question$id]]
question$default_points <- bundle$public$default_points
question$scoring_scale <- bundle$answers$scoring_scale
hidden_html <- as.character(short_answer_question_ui(question, 1L, 2L, show_answer = FALSE,
                                                      root_dir = bundle$root_dir))
revealed_html <- as.character(short_answer_question_ui(question, 1L, 2L, show_answer = TRUE,
                                                        root_dir = bundle$root_dir))
stopifnot(grepl("<table", hidden_html, fixed = TRUE),
          !grepl("The total rate is 30%", hidden_html, fixed = TRUE),
          grepl("The total rate is 30%", revealed_html, fixed = TRUE),
          grepl("10 — Fully correct", revealed_html, fixed = TRUE),
          grepl("8–9 — Minor error", revealed_html, fixed = TRUE),
          grepl("2–4 — Major error", revealed_html, fixed = TRUE))

con <- dbConnect(SQLite(), file.path(root, "quiz.sqlite"))
on.exit(dbDisconnect(con), add = TRUE)
exec <- function(sql, params = NULL) dbExecute(con, sql, params = params)
query <- function(sql, params = NULL) dbGetQuery(con, sql, params = params)
short_answer_bank_init(exec)
key <- short_answer_activate_bundle(bundle, "admin", exec, file.path(root, "data"))
active <- short_answer_load_active(query)
stopifnot(identical(active$bank_key, key), length(active$questions) == 2L,
          file.exists(file.path(root, "data", "review-quiz-banks", key,
                                "assets", "supply-demand.svg")),
          identical(active$questions[[1]]$answer_key$model_answer, "The total rate is 30%."))

# Re-activating the same prompts (for example after replacing an image) keeps
# the prior assets as a recoverable inactive version.
second_key <- short_answer_activate_bundle(bundle, "admin", exec, file.path(root, "data"))
versions <- query("SELECT bank_key,active FROM quiz_short_answer_banks ORDER BY bank_key;")
stopifnot(!identical(second_key, key), nrow(versions) == 2L, sum(versions$active) == 1L,
          file.exists(file.path(root, "data", "review-quiz-banks", key,
                                "assets", "supply-demand.svg")))

# Altering either paired JSON file after the manifest was made must fail closed.
public$title <- "Tampered bank"
jsonlite::write_json(public, public_path, auto_unbox = TRUE, pretty = TRUE)
tampered_zip <- file.path(root, "tampered.zip")
make_zip(tampered_zip)
tamper_error <- tryCatch({ short_answer_parse_bundle(tampered_zip); NULL }, error = identity)
stopifnot(inherits(tamper_error, "error"),
          grepl("SHA-256 check failed", conditionMessage(tamper_error), fixed = TRUE))

cat("review-quiz short-answer bank smoke test passed\n")
