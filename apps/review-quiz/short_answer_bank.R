# Short-answer question-bank support for Review Quiz.
#
# An instructor uploads one ZIP containing the public questions, protected
# answers/rubrics, manifest, and any assets/ images. The public and answer files
# are paired by SHA-256 before activation. Answers remain in SQLite and are sent
# to student browsers only after the instructor reveals the current question.

short_answer_bank_init <- function(exec) {
  exec("CREATE TABLE IF NOT EXISTS quiz_short_answer_banks (
    bank_key      TEXT PRIMARY KEY,
    bank_id       TEXT NOT NULL,
    title         TEXT NOT NULL,
    public_json   TEXT NOT NULL,
    answers_json  TEXT NOT NULL,
    manifest_json TEXT NOT NULL,
    asset_dir     TEXT NOT NULL,
    question_count INTEGER NOT NULL,
    uploaded_by   TEXT,
    activated_at  TEXT DEFAULT CURRENT_TIMESTAMP,
    active        INTEGER DEFAULT 0
  );")
  exec("CREATE TABLE IF NOT EXISTS quiz_short_answer_state (
    id         INTEGER PRIMARY KEY CHECK(id = 1),
    bank_key   TEXT,
    current_q  INTEGER DEFAULT 1,
    revealed   INTEGER DEFAULT 0,
    updated_at TEXT DEFAULT CURRENT_TIMESTAMP
  );")
  exec("INSERT OR IGNORE INTO quiz_short_answer_state(id, current_q, revealed)
        VALUES(1, 1, 0);")
}

short_answer_json <- function(path) {
  tryCatch(
    jsonlite::fromJSON(path, simplifyVector = FALSE),
    error = function(e) stop("Could not read ", basename(path), ": ", conditionMessage(e))
  )
}

short_answer_sha256 <- function(path) {
  tolower(digest::digest(file = path, algo = "sha256", serialize = FALSE))
}

short_answer_scalar_text <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
}

short_answer_safe_zip_entries <- function(entries) {
  names <- gsub("\\\\", "/", entries$Name)
  bad_path <- startsWith(names, "/") |
    grepl("^[A-Za-z]:", names) |
    grepl("(^|/)\\.\\.(/|$)", names) |
    grepl("(^|/)\\.(/|$)", names)
  if (any(bad_path)) stop("ZIP contains an unsafe path: ", names[which(bad_path)[1]])
  if (anyDuplicated(names)) stop("ZIP contains duplicate file paths.")
  if (nrow(entries) > 100L) stop("ZIP contains more than 100 entries.")
  sizes <- suppressWarnings(as.numeric(entries$Length))
  sizes[is.na(sizes)] <- 0
  if (sum(sizes) > 20 * 1024^2) stop("ZIP expands beyond the 20 MB limit.")
  if (any(sizes > 10 * 1024^2)) stop("A ZIP entry exceeds the 10 MB per-file limit.")
  names
}

short_answer_validate_public <- function(public, root_dir) {
  if (!identical(as.integer(public$schema_version), 1L))
    stop("Public bank schema_version must be 1.")
  if (!short_answer_scalar_text(public$bank_id) || !short_answer_scalar_text(public$title))
    stop("Public bank needs non-empty bank_id and title fields.")
  if (!is.list(public$questions) || !length(public$questions))
    stop("Public bank must contain at least one question.")

  allowed_tiers <- c("knowledge_comprehension", "application_analysis", "synthesis_evaluation")
  ids <- character(length(public$questions))
  orders <- integer(length(public$questions))
  image_paths <- character()
  exhibit_counts <- c(none = 0L, table = 0L, image = 0L)

  for (i in seq_along(public$questions)) {
    q <- public$questions[[i]]
    forbidden <- intersect(names(q), c("model_answer", "answer", "rubric", "scoring_scale"))
    if (length(forbidden)) stop("Public question ", i, " contains protected answer data.")
    if (!short_answer_scalar_text(q$id) || !short_answer_scalar_text(q$prompt_markdown))
      stop("Public question ", i, " needs non-empty id and prompt_markdown fields.")
    ids[i] <- q$id
    orders[i] <- suppressWarnings(as.integer(q$order))
    if (is.na(orders[i]) || orders[i] < 1L) stop("Question ", q$id, " has an invalid order.")
    if (!short_answer_scalar_text(q$tier) || !q$tier %in% allowed_tiers)
      stop("Question ", q$id, " has an unsupported tier.")

    exhibit <- q$exhibit
    if (is.null(exhibit)) {
      exhibit_counts["none"] <- exhibit_counts["none"] + 1L
      next
    }
    if (!is.list(exhibit) || !short_answer_scalar_text(exhibit$type))
      stop("Question ", q$id, " has an invalid exhibit.")
    if (identical(exhibit$type, "table")) {
      exhibit_counts["table"] <- exhibit_counts["table"] + 1L
      if (!is.list(exhibit$columns) || length(exhibit$columns) < 2L ||
          !all(vapply(exhibit$columns, short_answer_scalar_text, logical(1))))
        stop("Table for ", q$id, " needs at least two named columns.")
      if (!is.list(exhibit$rows) || !length(exhibit$rows) ||
          !all(vapply(exhibit$rows, function(row) is.list(row) && length(row) == length(exhibit$columns), logical(1))))
        stop("Table for ", q$id, " has missing rows or inconsistent row widths.")
    } else if (identical(exhibit$type, "image")) {
      exhibit_counts["image"] <- exhibit_counts["image"] + 1L
      src <- gsub("\\\\", "/", exhibit$src %||% "")
      if (!grepl("^assets/[A-Za-z0-9._/-]+$", src) || grepl("(^|/)\\.\\.(/|$)", src))
        stop("Image for ", q$id, " must use a safe assets/... path.")
      if (!tolower(tools::file_ext(src)) %in% c("png", "jpg", "jpeg", "gif", "webp", "svg"))
        stop("Image for ", q$id, " has an unsupported file type.")
      if (!short_answer_scalar_text(exhibit$alt))
        stop("Image for ", q$id, " needs non-empty alt text.")
      asset_path <- do.call(file.path, as.list(c(root_dir, strsplit(src, "/", fixed = TRUE)[[1]])))
      if (!file.exists(asset_path)) stop("Missing bundled image: ", src)
      if (tolower(tools::file_ext(src)) == "svg") {
        svg <- paste(readLines(asset_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
        if (grepl("<script|<foreignObject|javascript:|\\son[a-z]+\\s*=", svg, ignore.case = TRUE))
          stop("SVG contains active content and cannot be uploaded: ", src)
      }
      image_paths <- c(image_paths, src)
    } else {
      stop("Question ", q$id, " has unsupported exhibit type: ", exhibit$type)
    }
  }
  if (anyDuplicated(ids)) stop("Question IDs must be unique.")
  if (anyDuplicated(orders)) stop("Question order values must be unique.")
  list(ids = ids, image_paths = unique(image_paths), exhibit_counts = exhibit_counts)
}

short_answer_validate_answers <- function(answers, public, public_info) {
  if (!identical(as.integer(answers$schema_version), 1L))
    stop("Answer bank schema_version must be 1.")
  if (!identical(answers$bank_id, public$bank_id))
    stop("Public and answer bank_id values do not match.")
  if (identical(as.integer(public$default_points %||% 0L), 10L)) {
    score_bands <- c("10", "8-9", "5-7", "2-4", "0-1")
    if (!is.list(answers$scoring_scale) || !all(score_bands %in% names(answers$scoring_scale)) ||
        !all(vapply(answers$scoring_scale[score_bands], short_answer_scalar_text, logical(1))))
      stop("A 10-point bank needs scoring-scale bands 10, 8-9, 5-7, 2-4, and 0-1.")
  }
  if (!is.list(answers$answers) || !length(answers$answers))
    stop("Answer bank must contain answer records.")
  answer_ids <- vapply(answers$answers, function(a) a$id %||% "", character(1))
  if (anyDuplicated(answer_ids) || !setequal(answer_ids, public_info$ids))
    stop("Answer IDs must match the public question IDs exactly.")
  for (answer in answers$answers) {
    if (!short_answer_scalar_text(answer$model_answer))
      stop("Answer ", answer$id %||% "(unknown)", " needs a model_answer.")
    rubric <- answer$rubric
    required <- c("full_credit", "partial_credit", "no_credit")
    if (!is.list(rubric) || !all(required %in% names(rubric)) ||
        !all(vapply(rubric[required], short_answer_scalar_text, logical(1))))
      stop("Answer ", answer$id, " needs full-, partial-, and no-credit criteria.")
  }
  invisible(TRUE)
}

short_answer_parse_bundle <- function(zip_path) {
  if (!file.exists(zip_path)) stop("Uploaded ZIP is no longer available.")
  entries <- tryCatch(utils::unzip(zip_path, list = TRUE),
                      error = function(e) stop("Could not read ZIP: ", conditionMessage(e)))
  if (!nrow(entries)) stop("ZIP is empty.")
  entry_names <- short_answer_safe_zip_entries(entries)
  required <- c("short-answer-bank.public.json", "short-answer-bank.answers.json",
                "short-answer-bank.manifest.json")
  required_entries <- lapply(required, function(name) entry_names[basename(entry_names) == name])
  if (any(lengths(required_entries) != 1L))
    stop("ZIP needs exactly one each of: ", paste(required, collapse = ", "), ".")
  roots <- unique(dirname(vapply(required_entries, `[[`, character(1), 1L)))
  if (length(roots) != 1L) stop("The three bank JSON files must be in the same ZIP folder.")

  extract_dir <- tempfile("review-quiz-bank-")
  dir.create(extract_dir, recursive = TRUE)
  tryCatch(utils::unzip(zip_path, exdir = extract_dir),
           error = function(e) stop("Could not extract ZIP: ", conditionMessage(e)))
  root_dir <- if (identical(roots, ".")) extract_dir else file.path(extract_dir, roots)
  paths <- setNames(file.path(root_dir, required), required)
  public <- short_answer_json(paths[[required[1]]])
  answers <- short_answer_json(paths[[required[2]]])
  manifest <- short_answer_json(paths[[required[3]]])

  if (!identical(as.integer(manifest$schema_version), 1L) ||
      !identical(tolower(manifest$algorithm %||% ""), "sha256") ||
      !identical(manifest$bank_id, public$bank_id))
    stop("Manifest schema, algorithm, or bank_id is invalid.")
  for (name in required[1:2]) {
    expected <- manifest$files[[name]] %||% ""
    actual <- short_answer_sha256(paths[[name]])
    if (!identical(tolower(expected), actual)) stop("SHA-256 check failed for ", name, ".")
  }

  public_info <- short_answer_validate_public(public, root_dir)
  short_answer_validate_answers(answers, public, public_info)
  list(
    public = public, answers = answers, manifest = manifest,
    public_text = paste(readLines(paths[[required[1]]], warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
    answers_text = paste(readLines(paths[[required[2]]], warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
    manifest_text = paste(readLines(paths[[required[3]]], warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
    root_dir = root_dir, image_paths = public_info$image_paths,
    exhibit_counts = public_info$exhibit_counts,
    question_count = length(public$questions)
  )
}

short_answer_activate_bundle <- function(bundle, user_id, exec, data_dir) {
  public_hash <- short_answer_sha256(file.path(bundle$root_dir, "short-answer-bank.public.json"))
  safe_id <- gsub("[^A-Za-z0-9_-]+", "-", bundle$public$bank_id)
  activation_nonce <- digest::digest(
    paste(public_hash, format(Sys.time(), "%Y%m%d%H%M%OS6"), stats::runif(1L), sep = "|"),
    algo = "sha256", serialize = FALSE
  )
  bank_key <- paste0(safe_id, "-", substr(public_hash, 1L, 12L), "-",
                     substr(activation_nonce, 1L, 8L))
  bank_dir <- file.path(data_dir, "review-quiz-banks", bank_key)
  assets_dir <- file.path(bank_dir, "assets")
  if (!dir.exists(assets_dir) && !dir.create(assets_dir, recursive = TRUE, showWarnings = FALSE))
    stop("Could not create the persistent bank asset directory.")
  for (src in bundle$image_paths) {
    source_path <- do.call(file.path, as.list(c(bundle$root_dir, strsplit(src, "/", fixed = TRUE)[[1]])))
    relative <- sub("^assets/", "", src)
    target <- do.call(file.path, as.list(c(assets_dir, strsplit(relative, "/", fixed = TRUE)[[1]])))
    dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(source_path, target, overwrite = TRUE, copy.mode = FALSE))
      stop("Could not persist bundled image: ", src)
  }
  exec("INSERT OR REPLACE INTO quiz_short_answer_banks
        (bank_key,bank_id,title,public_json,answers_json,manifest_json,asset_dir,
         question_count,uploaded_by,activated_at,active)
        VALUES(?,?,?,?,?,?,?,?,?,CURRENT_TIMESTAMP,0);",
       list(bank_key, bundle$public$bank_id, bundle$public$title,
            bundle$public_text, bundle$answers_text, bundle$manifest_text,
            assets_dir, bundle$question_count, user_id))
  exec("UPDATE quiz_short_answer_banks
        SET active=CASE WHEN bank_key=? THEN 1 ELSE 0 END;", list(bank_key))
  exec("UPDATE quiz_short_answer_state
        SET bank_key=?, current_q=1, revealed=0, updated_at=CURRENT_TIMESTAMP WHERE id=1;",
       list(bank_key))
  bank_key
}

.short_answer_resource_paths <- new.env(parent = emptyenv())

short_answer_register_assets <- function(bank_key, asset_dir) {
  prefix <- paste0("review-quiz-bank-", substr(digest::digest(bank_key, algo = "sha256"), 1L, 16L))
  if (!exists(prefix, envir = .short_answer_resource_paths, inherits = FALSE)) {
    shiny::addResourcePath(prefix, asset_dir)
    assign(prefix, TRUE, envir = .short_answer_resource_paths)
  }
  prefix
}

short_answer_load_active <- function(query) {
  rows <- query("SELECT bank_key,bank_id,title,public_json,answers_json,asset_dir,
                        question_count,activated_at
                 FROM quiz_short_answer_banks WHERE active=1
                 ORDER BY activated_at DESC LIMIT 1;")
  if (!nrow(rows)) return(NULL)
  public <- jsonlite::fromJSON(rows$public_json[1], simplifyVector = FALSE)
  answers <- jsonlite::fromJSON(rows$answers_json[1], simplifyVector = FALSE)
  answer_map <- setNames(answers$answers, vapply(answers$answers, `[[`, character(1), "id"))
  questions <- lapply(public$questions, function(q) {
    q$answer_key <- answer_map[[q$id]]
    q$default_points <- public$default_points
    q$scoring_scale <- answers$scoring_scale
    q
  })
  questions <- questions[order(vapply(questions, function(q) as.integer(q$order), integer(1)))]
  prefix <- short_answer_register_assets(rows$bank_key[1], rows$asset_dir[1])
  list(bank_key = rows$bank_key[1], bank_id = rows$bank_id[1], title = rows$title[1],
       question_count = as.integer(rows$question_count[1]), activated_at = rows$activated_at[1],
       response_limit_sentences = as.integer(public$response_limit_sentences %||% 2L),
       questions = questions, resource_prefix = prefix)
}

short_answer_exhibit_ui <- function(exhibit, resource_prefix = NULL, root_dir = NULL) {
  if (is.null(exhibit)) return(NULL)
  caption <- exhibit$caption %||% NULL
  if (identical(exhibit$type, "table")) {
    return(tags$figure(class = "sa-exhibit",
      if (!is.null(caption)) tags$figcaption(caption),
      tags$div(class = "table-responsive",
        tags$table(class = "table table-bordered table-condensed sa-table",
          tags$thead(tags$tr(lapply(exhibit$columns, tags$th))),
          tags$tbody(lapply(exhibit$rows, function(row) tags$tr(lapply(row, tags$td))))
        )
      ),
      if (short_answer_scalar_text(exhibit$notes)) tags$p(class = "sa-note", exhibit$notes)
    ))
  }
  if (identical(exhibit$type, "image")) {
    src <- if (!is.null(root_dir)) {
      path <- do.call(file.path, as.list(c(root_dir, strsplit(exhibit$src, "/", fixed = TRUE)[[1]])))
      mime <- switch(tolower(tools::file_ext(path)), svg = "image/svg+xml", jpg = "image/jpeg",
                     jpeg = "image/jpeg", png = "image/png", gif = "image/gif", webp = "image/webp")
      base64enc::dataURI(file = path, mime = mime)
    } else {
      paste0(resource_prefix, "/", sub("^assets/", "", exhibit$src))
    }
    return(tags$figure(class = "sa-exhibit",
      tags$img(src = src, alt = exhibit$alt, class = "sa-image"),
      if (!is.null(caption)) tags$figcaption(caption)
    ))
  }
  NULL
}

short_answer_question_ui <- function(question, number, total, revealed = FALSE,
                                     resource_prefix = NULL, root_dir = NULL,
                                     show_answer = revealed) {
  tier_names <- c(knowledge_comprehension = "Knowledge / comprehension",
                  application_analysis = "Application / analysis",
                  synthesis_evaluation = "Synthesis / evaluation")
  tagList(
    div(class = "sa-heading",
      span(class = "topic-pill", tier_names[[question$tier]] %||% question$tier),
      span(class = "sa-progress",
           paste0("Question ", number, " of ", total,
                  if (!is.null(question$default_points)) paste0(" • ", question$default_points, " points") else ""))
    ),
    tags$p(class = "q-text", question$prompt_markdown),
    short_answer_exhibit_ui(question$exhibit, resource_prefix, root_dir),
    tags$p(class = "sa-instruction", "Answer in 1–2 sentences."),
    if (isTRUE(show_answer)) tagList(
      div(class = "status-box status-correct", tags$strong("Model answer: "),
          question$answer_key$model_answer),
      div(class = "sa-rubric",
        tags$h5("Objective scoring criteria"),
        if (identical(as.integer(question$default_points %||% 0L), 10L) &&
            all(c("10", "8-9", "5-7", "2-4", "0-1") %in% names(question$scoring_scale))) tagList(
          tags$p(tags$strong("10 — Fully correct: "), question$answer_key$rubric$full_credit),
          tags$p(tags$strong("8–9 — Minor error: "), question$scoring_scale[["8-9"]]),
          tags$p(tags$strong("5–7 — Partial knowledge: "), question$answer_key$rubric$partial_credit),
          tags$p(tags$strong("2–4 — Major error: "), question$answer_key$rubric$no_credit),
          tags$p(tags$strong("0–1 — No demonstrated knowledge: "), question$scoring_scale[["0-1"]])
        ) else tagList(
          tags$p(tags$strong("Full credit: "), question$answer_key$rubric$full_credit),
          tags$p(tags$strong("Partial credit: "), question$answer_key$rubric$partial_credit),
          tags$p(tags$strong("No credit: "), question$answer_key$rubric$no_credit)
        )
      )
    ) else div(class = "status-box status-waiting", "Answer key hidden until the instructor reveals it.")
  )
}

short_answer_bank_tab_ui <- function() uiOutput("short_answer_panel")
short_answer_bank_admin_ui <- function() uiOutput("short_answer_admin_panel")

short_answer_bank_server <- function(input, output, session, rv, db_query, db_exec, data_dir) {
  short_answer_bank_init(db_exec)
  rv$short_answer_version <- 0L
  rv$short_answer_preview <- NULL

  bank_r <- reactivePoll(3000, session,
    checkFunc = function() {
      row <- db_query("SELECT COALESCE(MAX(activated_at),'') AS stamp,
                             COALESCE(MAX(active),0) AS active
                      FROM quiz_short_answer_banks;")
      paste(row$stamp[1], row$active[1], rv$short_answer_version, sep = "|")
    },
    valueFunc = function() short_answer_load_active(db_query)
  )
  state_r <- reactivePoll(2000, session,
    checkFunc = function() db_query("SELECT updated_at FROM quiz_short_answer_state WHERE id=1;")$updated_at[1],
    valueFunc = function() db_query("SELECT bank_key,current_q,revealed,updated_at
                                     FROM quiz_short_answer_state WHERE id=1;")
  )

  output$short_answer_panel <- renderUI({
    req(rv$authed)
    bank <- bank_r()
    if (is.null(bank)) return(div(class = "sa-shell",
      tags$h4("Short-answer practice"),
      tags$p(class = "text-muted", "No short-answer bank is active yet.")))
    state <- state_r()
    qnum <- max(1L, min(as.integer(state$current_q[1] %||% 1L), length(bank$questions)))
    div(class = "sa-shell",
      tags$h4(bank$title),
      short_answer_question_ui(bank$questions[[qnum]], qnum, length(bank$questions),
                               revealed = as.logical(state$revealed[1]),
                               resource_prefix = bank$resource_prefix)
    )
  })

  observeEvent(input$short_answer_upload, {
    req(rv$is_admin, input$short_answer_upload)
    rv$short_answer_preview <- tryCatch(
      short_answer_parse_bundle(input$short_answer_upload$datapath),
      error = function(e) e
    )
  })

  output$short_answer_admin_panel <- renderUI({
    req(rv$is_admin)
    rv$short_answer_version
    bank <- bank_r()
    state <- state_r()
    preview <- rv$short_answer_preview
    tagList(
      tags$hr(),
      tags$h4("Short-answer bank"),
      if (!is.null(bank)) {
        qnum <- max(1L, min(as.integer(state$current_q[1] %||% 1L), length(bank$questions)))
        tagList(
          wellPanel(
            tags$p(tags$strong("Active: "), bank$title,
                   tags$span(class = "text-muted", paste0(" (", length(bank$questions), " questions)"))),
            fluidRow(
              column(4, actionButton("sa_prev_btn", "← Previous", width = "100%",
                                     disabled = if (qnum <= 1L) "disabled" else NULL)),
              column(4, actionButton("sa_reveal_btn",
                                     if (as.logical(state$revealed[1])) "Hide answer" else "Reveal answer",
                                     class = if (as.logical(state$revealed[1])) "btn-warning" else "btn-success",
                                     width = "100%")),
              column(4, actionButton("sa_next_btn", "Next →", class = "btn-primary", width = "100%",
                                     disabled = if (qnum >= length(bank$questions)) "disabled" else NULL))
            ),
            selectInput("sa_jump_q", "Current short-answer question",
                        choices = setNames(seq_along(bank$questions),
                          vapply(seq_along(bank$questions), function(i)
                            paste0(i, ". ", bank$questions[[i]]$id, " — ",
                                   substr(bank$questions[[i]]$prompt_markdown, 1L, 70L)), character(1))),
                        selected = qnum, width = "100%"),
            short_answer_question_ui(bank$questions[[qnum]], qnum, length(bank$questions),
                                     revealed = TRUE, resource_prefix = bank$resource_prefix,
                                     show_answer = TRUE)
          )
        )
      } else tags$p(class = "text-muted", "No short-answer bank is active."),
      tags$h5("Upload a bank ZIP"),
      tags$p(class = "text-muted",
             "Choose one ZIP containing the public JSON, answers JSON, manifest JSON, and assets folder. Nothing changes until you click Activate bank."),
      fileInput("short_answer_upload", NULL, accept = c(".zip", "application/zip"),
                placeholder = "Choose question-bank ZIP…"),
      if (inherits(preview, "error"))
        div(class = "alert alert-danger", conditionMessage(preview))
      else if (!is.null(preview)) tagList(
        div(class = "alert alert-success",
          tags$strong("Validated: "), preview$public$title,
          tags$br(), sprintf("%d questions • %d tables • %d images",
                             preview$question_count, preview$exhibit_counts[["table"]],
                             preview$exhibit_counts[["image"]])),
        tags$details(open = NA,
          tags$summary("Preview questions and protected scoring keys"),
          tagList(lapply(seq_along(preview$public$questions), function(i) {
            q <- preview$public$questions[[i]]
            answer_map <- setNames(preview$answers$answers,
                                   vapply(preview$answers$answers, `[[`, character(1), "id"))
            q$answer_key <- answer_map[[q$id]]
            q$default_points <- preview$public$default_points
            q$scoring_scale <- preview$answers$scoring_scale
            tags$details(class = "sa-preview-item",
              tags$summary(paste0(i, ". ", q$id, " — ", substr(q$prompt_markdown, 1L, 90L))),
              short_answer_question_ui(q, i, preview$question_count, revealed = TRUE,
                                       root_dir = preview$root_dir, show_answer = TRUE)
            )
          }))
        ),
        actionButton("short_answer_activate", "Activate bank", class = "btn-success")
      )
    )
  })

  set_state <- function(current_q = NULL, revealed = NULL) {
    if (!is.null(current_q))
      db_exec("UPDATE quiz_short_answer_state SET current_q=?,revealed=0,updated_at=CURRENT_TIMESTAMP WHERE id=1;",
              list(as.integer(current_q)))
    if (!is.null(revealed))
      db_exec("UPDATE quiz_short_answer_state SET revealed=?,updated_at=CURRENT_TIMESTAMP WHERE id=1;",
              list(as.integer(revealed)))
  }

  observeEvent(input$sa_prev_btn, {
    req(rv$is_admin); current <- as.integer(isolate(state_r())$current_q[1]); if (current > 1L) set_state(current - 1L)
  })
  observeEvent(input$sa_next_btn, {
    req(rv$is_admin); bank <- isolate(bank_r()); current <- as.integer(isolate(state_r())$current_q[1])
    if (!is.null(bank) && current < length(bank$questions)) set_state(current + 1L)
  })
  observeEvent(input$sa_jump_q, {
    req(rv$is_admin); target <- suppressWarnings(as.integer(input$sa_jump_q))
    if (!is.na(target) && target != as.integer(isolate(state_r())$current_q[1])) set_state(target)
  }, ignoreInit = TRUE)
  observeEvent(input$sa_reveal_btn, {
    req(rv$is_admin); revealed <- as.logical(isolate(state_r())$revealed[1]); set_state(revealed = !revealed)
  })
  observeEvent(input$short_answer_activate, {
    req(rv$is_admin, input$short_answer_upload)
    bundle <- tryCatch(short_answer_parse_bundle(input$short_answer_upload$datapath), error = function(e) e)
    if (inherits(bundle, "error")) {
      showNotification(paste("Bank not activated:", conditionMessage(bundle)), type = "error", duration = 10)
      return()
    }
    result <- tryCatch(short_answer_activate_bundle(bundle, rv$user_id, db_exec, data_dir),
                       error = function(e) e)
    if (inherits(result, "error")) {
      showNotification(paste("Bank not activated:", conditionMessage(result)), type = "error", duration = 10)
      return()
    }
    rv$short_answer_preview <- NULL
    rv$short_answer_version <- rv$short_answer_version + 1L
    showNotification(sprintf("Activated %d short-answer questions.", bundle$question_count), type = "message")
  })

  invisible(list(bank = bank_r, state = state_r))
}
