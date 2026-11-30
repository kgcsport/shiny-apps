try(writeLines(substr(basename(getwd()), 1, 15), "/proc/self/comm"), silent = TRUE)
# app.R — Review Quiz
# Real-time multiple-choice quiz for in-class review.
# Instructor controls pacing (Admin tab); students answer on phones/laptops.
# Questions: upload a CSV via Admin tab, or fall back to built-in defaults.
# Auth: class-job-market.sqlite (shared users table).

library(shiny); library(DBI); library(RSQLite); library(bcrypt); library(dplyr); library(ggplot2); library(DT)

this_file <- ""
for (i in rev(seq_len(sys.nframe()))) {
  candidate_file <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
  if (!is.null(candidate_file) && nzchar(candidate_file)) {
    this_file <- normalizePath(candidate_file, winslash = "/", mustWork = TRUE)
    break
  }
}
this_dir <- if (nzchar(this_file)) dirname(this_file) else getwd()
shared_sqlite_candidates <- c(
  file.path(this_dir, "..", "_shared", "sqlite.R"),
  file.path("apps", "_shared", "sqlite.R"),
  file.path("_shared", "sqlite.R"),
  file.path("..", "_shared", "sqlite.R"),
  file.path("/srv/shiny-server", "_shared", "sqlite.R")
)
shared_sqlite <- Filter(file.exists, shared_sqlite_candidates)
if (!length(shared_sqlite)) {
  stop("Cannot find shared SQLite helper from ", getwd(), ". Tried: ", paste(shared_sqlite_candidates, collapse = ", "))
}
shared_sqlite <- shared_sqlite[[1]]
source(shared_sqlite)
source(file.path(dirname(shared_sqlite), "demo_login.R"))
source(file.path(this_dir, "short_answer_bank.R"))

`%||%` <- function(a, b) if (!is.null(a) && !is.na(a) && nzchar(as.character(a))) a else b
logf   <- function(...) cat(format(Sys.time()), "-", paste(...), "\n", file = stderr())

# ── Built-in questions (fallback when no CSV has been uploaded) ───────────────
QUESTIONS_DEFAULT <- list(
  list(
    num     = 1L,
    topic   = "GDP Components",
    text    = "A U.S. firm licenses software to a German company. Which GDP component does this enter?",
    opts    = c(A = "C — Consumption",
                B = "I — Investment",
                C = "G — Government spending",
                D = "NX — Net Exports"),
    correct = "D",
    explain = "A foreign buyer purchases a domestically produced service → U.S. export → NX."
  ),
  list(
    num     = 2L,
    topic   = "Real vs. Nominal GDP",
    text    = "Nominal GDP: $400B → $440B. GDP deflator: 100 → 110. Real GDP growth was:",
    opts    = c(A = "10%", B = "5%", C = "0%", D = "−10%"),
    correct = "C",
    explain = "Real GDP = $440B / 1.10 = $400B — same as the prior year. All of the nominal gain was inflation."
  ),
  list(
    num     = 3L,
    topic   = "Solow Model",
    text    = "In the Solow model a higher savings rate permanently raises:",
    opts    = c(A = "The long-run growth rate of output",
                B = "The steady-state level of output per worker",
                C = "Both the growth rate and the level",
                D = "Neither — savings rate has no long-run effect"),
    correct = "B",
    explain = "Higher s raises steady-state k* and y* (a level effect), but the long-run growth rate is pinned by technology — same for all savings rates."
  ),
  list(
    num     = 4L,
    topic   = "Rule of 70 / CAGR",
    text    = "Real GDP per capita grew from $8,000 to $16,000 over 20 years. Using the Rule of 70, what annual growth rate does this imply?",
    opts    = c(A = "1.75%", B = "2.5%", C = "3.5%", D = "5%"),
    correct = "C",
    explain = "GDP doubled in 20 years → g ≈ 70/20 = 3.5%. CAGR formula confirms: (16/8)^(1/20) − 1 = 2^0.05 − 1 ≈ 3.5%."
  ),
  list(
    num     = 5L,
    topic   = "Business Cycle Phases",
    text    = "GDP has been rising for several quarters and growth this quarter is approximately zero — the economy is about to turn downward. This turning point is called a:",
    opts    = c(A = "Trough — the end of recession",
                B = "Recession — output is falling",
                C = "Expansion — output is rising",
                D = "Peak — the end of expansion where g ≈ 0"),
    correct = "D",
    explain = "Peak = end of expansion (g ≈ 0, about to fall). Trough = end of recession (g ≈ 0, about to rise). Expansion = rising output; contraction/recession = falling output."
  ),
  list(
    num     = 6L,
    topic   = "Keynesian Multiplier",
    text    = "MPC = 0.80. Congress raises spending by $150 billion. By how much does GDP change?",
    opts    = c(A = "$150 billion", B = "$450 billion",
                C = "$600 billion", D = "$750 billion"),
    correct = "D",
    explain = "Multiplier = 1/(1−0.8) = 5.  ΔGDP = 5 × $150B = $750B."
  ),
  list(
    num     = 7L,
    topic   = "Fiscal Policy",
    text    = "A state cuts spending during a recession to balance its budget. This is:",
    opts    = c(A = "Counter-cyclical — it stabilizes the economy",
                B = "Pro-cyclical — it amplifies the downturn",
                C = "Neutral — spending and taxes move together",
                D = "An automatic stabilizer"),
    correct = "B",
    explain = "Pro-cyclical: cutting spending during a contraction reduces AD further and deepens the recession."
  ),
  list(
    num     = 8L,
    topic   = "Quantity Theory of Money",
    text    = "The money supply M doubles. V and Y remain fixed. The price level P:",
    opts    = c(A = "Stays the same",
                B = "Rises by 50%",
                C = "Doubles",
                D = "Quadruples"),
    correct = "C",
    explain = "MV = PY → doubling M with V, Y fixed means P must double. Quantity theory: money growth → proportional inflation."
  )
)

# length(questions_r()) is now dynamic — see load_questions() below

# ── Database ──────────────────────────────────────────────────────────────────
app_data_dir <- local({
  dir <- NULL
  function() {
    if (!is.null(dir)) return(dir)
    root <- appdata_root(getwd())
    d    <- file.path(root, "data")
    if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
    dir  <<- normalizePath(d, winslash = "/", mustWork = TRUE)
    dir
  }
})

DB_PATH <- shared_db_path()
conn    <- NULL
get_con <- function() {
  if (is.null(conn) || !DBI::dbIsValid(conn)) {
    conn <<- connect_sqlite(DB_PATH)
  }
  conn
}
db_exec  <- function(sql, params = NULL) DBI::dbExecute(get_con(), sql, params = params)
db_query <- function(sql, params = NULL) DBI::dbGetQuery(get_con(), sql, params = params)

ensure_state <- function() {
  db_exec("INSERT OR REPLACE INTO quiz_state(id, current_q, revealed, self_paced, session_key)
    SELECT 1,
      COALESCE((SELECT current_q  FROM quiz_state WHERE id=1), 1),
      COALESCE((SELECT revealed   FROM quiz_state WHERE id=1), 0),
      COALESCE((SELECT self_paced FROM quiz_state WHERE id=1), 0),
      COALESCE((SELECT session_key FROM quiz_state WHERE id=1), 1);")
}

init_db <- function() {
  # Defensive: other apps own the users table, but make sure 'active' exists
  # regardless of which app starts first against a fresh DB.
  try(db_exec("ALTER TABLE users ADD COLUMN active INTEGER DEFAULT 1;"), silent = TRUE)

  db_exec("CREATE TABLE IF NOT EXISTS quiz_state (
    id         INTEGER PRIMARY KEY CHECK(id = 1),
    current_q  INTEGER DEFAULT 1,
    revealed   INTEGER DEFAULT 0,
    self_paced INTEGER DEFAULT 0,
    session_key INTEGER DEFAULT 1,
    updated_at TEXT    DEFAULT (CURRENT_TIMESTAMP)
  );")
  tryCatch(
    db_exec("ALTER TABLE quiz_state ADD COLUMN self_paced INTEGER DEFAULT 0;"),
    error = function(e) NULL
  )
  tryCatch(
    db_exec("ALTER TABLE quiz_state ADD COLUMN session_key INTEGER DEFAULT 1;"),
    error = function(e) NULL
  )
  ensure_state()

  # Review Quiz is an optional front end to the course wallet. Create the shared
  # ledger defensively so the quiz can start before the class-job-market app.
  db_exec("CREATE TABLE IF NOT EXISTS token_ledger(
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    user_id TEXT NOT NULL,
    display_name TEXT,
    source_type TEXT,
    source_id INTEGER,
    amount REAL NOT NULL,
    earning INTEGER DEFAULT 1,
    note TEXT,
    created_at TEXT DEFAULT CURRENT_TIMESTAMP
  );")

  # A session can be released only once. This prevents a refresh or double click
  # from paying the same quiz score twice.
  db_exec("CREATE TABLE IF NOT EXISTS quiz_token_sessions (
    session_key INTEGER PRIMARY KEY,
    label TEXT NOT NULL,
    tokens_per_correct REAL NOT NULL,
    released_at TEXT DEFAULT CURRENT_TIMESTAMP
  );")
  db_exec("CREATE TABLE IF NOT EXISTS quiz_token_payouts (
    session_key INTEGER NOT NULL,
    user_id TEXT NOT NULL,
    correct_count INTEGER NOT NULL,
    amount REAL NOT NULL,
    ledger_id INTEGER,
    awarded_at TEXT DEFAULT CURRENT_TIMESTAMP,
    PRIMARY KEY(session_key, user_id)
  );")

  db_exec("CREATE TABLE IF NOT EXISTS quiz_responses (
    response_id  INTEGER PRIMARY KEY AUTOINCREMENT,
    user_id      TEXT    NOT NULL,
    q_num        INTEGER NOT NULL,
    answer       TEXT    NOT NULL,
    submitted_at TEXT    DEFAULT (CURRENT_TIMESTAMP),
    UNIQUE(user_id, q_num)
  );")

  db_exec("CREATE TABLE IF NOT EXISTS quiz_aliases (
    user_id TEXT PRIMARY KEY,
    alias   TEXT NOT NULL
  );")

  db_exec("CREATE TABLE IF NOT EXISTS quiz_questions (
    q_num   INTEGER PRIMARY KEY,
    topic   TEXT NOT NULL,
    text    TEXT NOT NULL,
    opt_a   TEXT NOT NULL,
    opt_b   TEXT NOT NULL,
    opt_c   TEXT NOT NULL,
    opt_d   TEXT NOT NULL,
    correct TEXT NOT NULL,
    explain TEXT
  );")

  db_exec("CREATE TABLE IF NOT EXISTS quiz_submissions (
    sub_id       INTEGER PRIMARY KEY AUTOINCREMENT,
    user_id      TEXT NOT NULL,
    topic        TEXT NOT NULL,
    text         TEXT NOT NULL,
    opt_a        TEXT NOT NULL,
    opt_b        TEXT NOT NULL,
    opt_c        TEXT NOT NULL,
    opt_d        TEXT NOT NULL,
    correct      TEXT NOT NULL,
    explain      TEXT,
    submitted_at TEXT DEFAULT (CURRENT_TIMESTAMP),
    status       TEXT DEFAULT 'pending'
  );")

  short_answer_bank_init(db_exec)
}
init_db()

# ── Question loading ──────────────────────────────────────────────────────────
# Returns questions from the DB if any have been uploaded, else built-in defaults.
load_questions <- function() {
  rows <- db_query("SELECT * FROM quiz_questions ORDER BY q_num;")
  if (!nrow(rows)) return(QUESTIONS_DEFAULT)
  lapply(seq_len(nrow(rows)), function(i) {
    r <- rows[i, ]
    list(
      num     = as.integer(r$q_num),
      topic   = r$topic,
      text    = r$text,
      opts    = c(A = r$opt_a, B = r$opt_b, C = r$opt_c, D = r$opt_d),
      correct = r$correct,
      explain = r$explain %||% ""
    )
  })
}

# Parse and validate a CSV file path → data frame ready for DB insert, or stop() on error.
parse_question_csv <- function(path) {
  df <- tryCatch(read.csv(path, stringsAsFactors = FALSE),
                 error = function(e) stop("Could not read CSV: ", conditionMessage(e)))
  required <- c("q_num", "topic", "text", "opt_a", "opt_b", "opt_c", "opt_d", "correct")
  missing  <- setdiff(required, names(df))
  if (length(missing)) stop("Missing columns: ", paste(missing, collapse = ", "))
  df$correct <- toupper(trimws(df$correct))
  bad <- df$correct[!df$correct %in% c("A","B","C","D")]
  if (length(bad)) stop("'correct' must be A/B/C/D. Found: ", paste(unique(bad), collapse = ", "))
  if (!"explain" %in% names(df)) df$explain <- ""
  df[, c("q_num","topic","text","opt_a","opt_b","opt_c","opt_d","correct","explain")]
}

# ── Helpers ───────────────────────────────────────────────────────────────────
get_state <- function()
  db_query("SELECT current_q, revealed, self_paced, session_key FROM quiz_state WHERE id=1;")

# Class Job Market owns the shared account and session record. Review Quiz
# validates that session when the browser presents it; its credential fallback
# checks the same shared users table so an unavailable cookie never blocks class.
lookup_shared_session <- function(token, query = db_query) {
  if (!nzchar(token %||% "")) return(data.frame())
  tryCatch(
    query(
      "SELECT u.user_id, u.display_name, u.is_admin, u.active
       FROM arcade_sessions s
       JOIN users u ON u.user_id=s.user_id
       WHERE s.token=? AND s.expires_at > CURRENT_TIMESTAMP;",
      list(token)
    ),
    error = function(e) data.frame()
  )
}

get_scores <- function(questions = load_questions()) {
  resps <- db_query("
    SELECT qr.user_id,
           COALESCE(qa.alias, u.display_name) AS display_name,
           qr.q_num, qr.answer
    FROM quiz_responses qr
    JOIN users u ON qr.user_id = u.user_id
    LEFT JOIN quiz_aliases qa ON qr.user_id = qa.user_id;")
  if (!nrow(resps)) return(data.frame(user_id=character(), display_name=character(), score=integer()))
  cm <- setNames(
    vapply(questions, `[[`, character(1), "correct"),
    vapply(questions, `[[`, integer(1),   "num"))
  resps$is_correct <- cm[as.character(resps$q_num)] == resps$answer
  resps |>
    dplyr::group_by(user_id, display_name) |>
    dplyr::summarise(score = sum(is_correct, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(score))
}

# The leaderboard may use a student-chosen alias. Token records use the roster
# display name instead, so the course wallet remains auditable.
get_payout_scores <- function(questions = load_questions(), query = db_query) {
  resps <- query("
    SELECT qr.user_id, u.display_name, qr.q_num, qr.answer
    FROM quiz_responses qr
    JOIN users u ON qr.user_id = u.user_id
    WHERE COALESCE(u.is_admin,0)=0;")
  if (!nrow(resps)) {
    return(data.frame(user_id=character(), display_name=character(), correct_count=integer()))
  }
  answer_key <- setNames(
    vapply(questions, `[[`, character(1), "correct"),
    vapply(questions, `[[`, integer(1), "num")
  )
  resps$is_correct <- answer_key[as.character(resps$q_num)] == resps$answer
  resps |>
    dplyr::group_by(user_id, display_name) |>
    dplyr::summarise(correct_count = sum(is_correct, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(correct_count), display_name)
}

get_review_sprint_release <- function(session_key, query = db_query) {
  query("SELECT session_key, label, tokens_per_correct, released_at
            FROM quiz_token_sessions WHERE session_key=?;", list(as.integer(session_key)))
}

with_quiz_transaction <- function(fun) {
  con <- get_con()
  DBI::dbWithTransaction(con, fun(con))
}

release_review_sprint <- function(session_key, label, tokens_per_correct,
                                  questions = load_questions(), query = db_query,
                                  transaction = with_quiz_transaction) {
  session_key <- as.integer(session_key)
  rate <- as.numeric(tokens_per_correct)
  scores <- get_payout_scores(questions, query = query)
  if (!nrow(scores)) stop("No student answers are available to award.")
  if (is.na(rate) || rate < 0 || !nzchar(trimws(label %||% ""))) {
    stop("A non-negative token rate and ledger label are required.")
  }
  transaction(function(con) {
    if (nrow(DBI::dbGetQuery(con,
      "SELECT 1 FROM quiz_token_sessions WHERE session_key=?;", params = list(session_key)))) {
      stop("This quiz session has already been released.")
    }
    DBI::dbExecute(con,
      "INSERT INTO quiz_token_sessions(session_key,label,tokens_per_correct) VALUES(?,?,?);",
      params = list(session_key, trimws(label), rate))
    for (i in seq_len(nrow(scores))) {
      amount <- round(scores$correct_count[i] * rate, 2)
      ledger_id <- NA_integer_
      if (amount > 0) {
        DBI::dbExecute(con,
          "INSERT INTO token_ledger(user_id,display_name,source_type,source_id,amount,earning,note)
           VALUES(?,?,?,?,?,1,?);",
          params = list(scores$user_id[i], scores$display_name[i], "review_quiz", session_key,
                        amount, sprintf("%s: %d correct × %s", trimws(label),
                                        scores$correct_count[i], format(rate, trim = TRUE))))
        ledger_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id;")$id[1]
      }
      DBI::dbExecute(con,
        "INSERT INTO quiz_token_payouts(session_key,user_id,correct_count,amount,ledger_id)
         VALUES(?,?,?,?,?);",
        params = list(session_key, scores$user_id[i], scores$correct_count[i], amount, ledger_id))
    }
  })
  list(scores = scores, total = sum(round(scores$correct_count * rate, 2)))
}

# ── CSS ───────────────────────────────────────────────────────────────────────
quiz_css <- HTML("
  .ans-btn  { width:100%; margin:5px 0; font-size:1.05em; padding:12px 16px;
               text-align:left; border-radius:6px; }
  .ans-selected { background:#1B4F72 !important; color:#fff !important;
                  border-color:#1B4F72 !important; opacity:1 !important; }
  .ans-btn:disabled { opacity:0.45; }
  .q-text   { font-size:1.15em; line-height:1.6; margin:14px 0; }
  .topic-pill { background:#951829; color:#fff; border-radius:12px;
                padding:2px 10px; font-size:0.82em; font-weight:600; }
  .status-box { border-radius:8px; padding:14px 18px; font-size:1.1em;
                font-weight:600; margin-top:10px; }
  .status-waiting  { background:#fff3cd; color:#856404; border:1px solid #ffc107; }
  .status-correct  { background:#d4edda; color:#155724; border:1px solid #28a745; }
  .status-wrong    { background:#f8d7da; color:#721c24; border:1px solid #dc3545; }
  .explain-box     { background:#f8f9fa; border-left:4px solid #6c757d;
                     padding:10px 14px; margin-top:10px; font-size:0.95em; color:#555; }
  .score-chip { background:#641A2B; color:#fff; border-radius:12px;
                padding:3px 12px; font-size:0.9em; font-weight:600; margin-right:10px; }
  .big-count  { font-size:3em; font-weight:700; color:#951829; line-height:1; }
  .sa-shell { max-width:820px; padding:16px 0 32px; }
  .sa-heading { display:flex; justify-content:space-between; align-items:center; gap:12px; }
  .sa-progress { color:#777; font-size:.9em; }
  .sa-exhibit { margin:18px 0; padding:12px; background:#fff; border:1px solid #ddd;
                border-radius:8px; text-align:center; }
  .sa-exhibit figcaption { font-weight:600; margin-bottom:10px; }
  .sa-image { display:block; max-width:100%; max-height:520px; height:auto; margin:0 auto; }
  .sa-table { margin:0 auto; text-align:left; background:#fff; }
  .sa-note, .sa-instruction { color:#666; font-size:.9em; margin-top:8px; }
  .sa-rubric { margin-top:12px; padding:12px 16px; background:#f8f9fa;
               border-left:4px solid #951829; }
  .sa-rubric p { margin:6px 0; }
  .sa-preview-item { margin:8px 0; padding:8px; border:1px solid #ddd; border-radius:6px; }
  .sa-preview-item > summary { cursor:pointer; font-weight:600; }
")

shared_auth_js <- tags$script(HTML("
(function() {
  var jobMarketLogin = '../class-job-market/?return_to=%2Freview-quiz%2F';
  function getCookie(name) {
    var parts = document.cookie ? document.cookie.split('; ') : [];
    for (var i = 0; i < parts.length; i++) {
      var pair = parts[i].split('=');
      if (pair[0] === name) return decodeURIComponent(pair.slice(1).join('='));
    }
    return '';
  }
  function sendAuthCookie() {
    Shiny.setInputValue('auth_cookie', getCookie('arcade_token'), {priority: 'event'});
  }
  $(document).on('shiny:sessioninitialized', sendAuthCookie);
  $(sendAuthCookie);
  Shiny.addCustomMessageHandler('redirect_to_job_market', function(msg) {
    window.location.replace((msg && msg.url) || jobMarketLogin);
  });
})();
"))

# ── Login UI ──────────────────────────────────────────────────────────────────
login_ui <- function(msg = NULL) {
  fluidPage(
    tags$head(tags$style(quiz_css)),
    titlePanel("Midterm 2 Review Quiz"),
    if (!is.null(msg)) div(style = "color:#b00020; font-weight:bold; margin-bottom:10px;", msg),
    div(style = "max-width:420px;",
      tags$p("Checking your Class Job Market sign-in…"),
      tags$p(tags$small("If you are not signed in, you will be sent there and returned here after sign-in.")),
      demo_login_ui
    )
  )
}

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- fluidPage(
  tags$head(tags$style(quiz_css), shared_auth_js),
  uiOutput("demo_banner"),
  uiOutput("app_ui")
)

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  dm       <- demo_server_init(session, DB_PATH)
  db_exec  <- dm$db_exec
  db_query <- dm$db_query
  .is_demo <- dm$is_demo

  rv <- reactiveValues(authed = FALSE, user_id = NULL, name = NULL, alias = NULL,
                       is_admin = FALSE, my_q = 1L, payout_version = 0L,
                       auth_redirected = FALSE)

  short_answer_bank_server(input, output, session, rv, db_query, db_exec, app_data_dir())

  output$demo_banner <- renderUI(demo_banner_ui(.is_demo, rv$is_admin))

  # ── Auth ────────────────────────────────────────────────────────────────────
  output$app_ui <- renderUI({
    if (!rv$authed) return(login_ui())

    tabs <- list(
      tabPanel("My Answer",        uiOutput("link_ui"), uiOutput("alias_ui"), uiOutput("student_panel")),
      tabPanel("Short Answers",    short_answer_bank_tab_ui()),
      tabPanel("Leaderboard",      uiOutput("display_panel")),
      tabPanel("Submit Question",  uiOutput("submit_q_panel"))
    )
    if (rv$is_admin) tabs <- c(tabs, list(tabPanel("Admin", uiOutput("admin_panel"))))

    do.call(navbarPage, c(
      list(title = "Review Quiz",
           header = div(style = "float:right; margin-top:4px;",
             uiOutput("score_chip", inline = TRUE),
             tags$span(style = "font-size:.82em;color:#666;margin-left:8px;",
                       "Signed in through Class Job Market"))),
      tabs))
  })

  finish_login <- function(row, source = "shared session") {
    rv$authed   <- TRUE
    rv$user_id  <- row$user_id[1]
    rv$name     <- row$display_name[1] %||% row$user_id[1]
    rv$is_admin <- as.logical(row$is_admin[1])
    rv$my_q     <- 1L
    al <- db_query("SELECT alias FROM quiz_aliases WHERE user_id=?;", list(row$user_id[1]))
    rv$alias <- if (nrow(al)) al$alias[1] else NULL
    logf("LOGIN (", source, "):", row$user_id[1])
  }

  observeEvent(input$auth_cookie, {
    if (rv$authed || .is_demo) return()
    row <- lookup_shared_session(input$auth_cookie %||% "", query = db_query)
    if (!nrow(row) || isTRUE(as.integer(row$active[1] %||% 1L) == 0L)) {
      if (!rv$auth_redirected) {
        rv$auth_redirected <- TRUE
        session$sendCustomMessage("redirect_to_job_market", list(
          url = "../class-job-market/?return_to=%2Freview-quiz%2F"
        ))
      }
      return()
    }
    finish_login(row)
  }, ignoreInit = FALSE)

  # ── Reactive polls ───────────────────────────────────────────────────────────
  # Poll every 2000ms: quiz state changes when instructor reveals/advances.
  state_r <- reactivePoll(2000, session,
    checkFunc  = function() db_query("SELECT updated_at FROM quiz_state WHERE id=1;")$updated_at[1],
    valueFunc  = get_state
  )

  # Poll every 2000ms: student responses during live review.
  responses_r <- reactivePoll(2000, session,
    checkFunc  = function() db_query("SELECT COUNT(*) n FROM quiz_responses;")$n[1],
    valueFunc  = function() db_query("
      SELECT qr.user_id, qr.q_num, qr.answer, qr.submitted_at, u.display_name
      FROM quiz_responses qr JOIN users u ON qr.user_id = u.user_id;")
  )

  # Poll every 5000ms: question bank changes only on admin upload/edit.
  questions_r <- reactivePoll(5000, session,
    checkFunc = function() db_query("SELECT COUNT(*) n FROM quiz_questions;")$n[1],
    valueFunc = load_questions
  )

  # Poll every 5000ms: pending student question submissions for admin review.
  submissions_r <- reactivePoll(5000, session,
    checkFunc = function()
      db_query("SELECT COUNT(*) n FROM quiz_submissions WHERE status='pending';")$n[1],
    valueFunc = function()
      db_query("SELECT * FROM quiz_submissions WHERE status='pending' ORDER BY submitted_at;")
  )

  # ── Score chip (navbar) ──────────────────────────────────────────────────────
  output$score_chip <- renderUI({
    req(rv$user_id); responses_r()
    sc  <- get_scores(questions_r())
    my  <- sc$score[sc$user_id == rv$user_id]
    my  <- if (length(my)) my[1] else 0L
    qs  <- state_r()$current_q[1]
    span(class = "score-chip",
         paste0(rv$alias %||% rv$name, "  ", my, "/", qs - 1, " correct"))
  })

  # ──  Participate link above alias_ui, left of score chip ──────────────────────
  output$link_ui <- renderUI({
    tags$p(style = "color:#888; font-size:0.85em; margin-top:6px;",
           "To participate, visit: ",
           tags$a(href = "http://shiny.kylecoombs.com/review-quiz/",
                  "shiny.kylecoombs.com/review-quiz"))
  })

  # ── Alias input (separate so it isn't wiped by state_r() re-renders) ─────────
  output$alias_ui <- renderUI({
    req(rv$authed)
    div(style = "max-width:660px; padding:10px 0 4px;",
      div(style = "display:flex; align-items:center; gap:8px;",
        textInput("alias_input", NULL,
                  value       = rv$alias %||% rv$name,
                  placeholder = "Leaderboard name",
                  width       = "220px"),
        actionButton("save_alias_btn", "Save name", class = "btn-sm btn-default")
      )
    )
  })

  # ── Student panel ─────────────────────────────────────────────────────────────
  output$student_panel <- renderUI({
    req(rv$authed)
    responses_r()   # invalidate when any response is submitted
    qs         <- state_r()
    sp         <- isTRUE(as.logical(qs$self_paced[1]))
    n_qs       <- length(questions_r())
    qnum <- if (sp)
      max(1L, min(rv$my_q, n_qs))
    else
      max(1L, min(as.integer(qs$current_q[1] %||% 1L), n_qs))
    q    <- questions_r()[[qnum]]
    uid  <- rv$user_id

    existing <- db_query(
      "SELECT answer FROM quiz_responses WHERE user_id=? AND q_num=?;",
      list(uid, qnum))
    answered <- nrow(existing) > 0
    my_ans   <- if (answered) existing$answer[1] else NULL
    rev      <- if (sp) answered else as.logical(qs$revealed[1])

    div(style = "max-width:660px; padding:16px 0;",
      # Self-paced navigation bar
      if (sp) div(style = "display:flex; align-items:center; gap:8px; margin-bottom:10px;",
        actionButton("student_prev_btn", "\u2190 Prev", class = "btn-sm btn-default",
                     disabled = if (qnum <= 1L) "disabled" else NULL),
        tags$span(style = "color:#555; font-size:0.9em;",
                  paste0("Q", qnum, " of ", n_qs)),
        actionButton("student_next_btn", "Next \u2192", class = "btn-sm btn-primary",
                     disabled = if (qnum >= n_qs) "disabled" else NULL)
      ),
      # Question header
      tags$p(
        span(class = "topic-pill", q$topic),
        if (!sp) tags$span(style = "color:#888; margin-left:10px; font-size:0.88em;",
                           paste0("Q", qnum, " of ", n_qs))
      ),
      tags$p(class = "q-text", q$text),

      if (!rev) {
        tagList(
          lapply(names(q$opts), function(ltr) {
            is_sel <- identical(ltr, my_ans)
            actionButton(
              inputId = paste0("ans_btn_", ltr),
              label   = paste0(ltr, ".  ", q$opts[[ltr]]),
              class   = paste("btn btn-outline-secondary ans-btn",
                              if (is_sel) "ans-selected" else ""),
              onclick = sprintf(
                "Shiny.setInputValue('submit_ans','%s',{priority:'event'})", ltr)
            )
          }),
          if (answered)
            tags$p(style = "color:#555; font-size:0.85em; margin-top:6px;",
                   "\u2713  Locked in: ", tags$strong(my_ans),
                   if (sp) " \u2014 answer shown after submission."
                   else " \u2014 you can still switch.")
          else
            tags$p(style = "color:#888; font-size:0.85em; margin-top:6px;",
                   "Tap an answer to submit.")
        )
      } else {
        is_right <- isTRUE(my_ans == q$correct)
        tagList(
          div(class = paste("status-box", if (is_right) "status-correct" else "status-wrong"),
            if (is_right)
              tagList("\u2705  Correct! — ", tags$strong(q$opts[[q$correct]]))
            else if (!is.null(my_ans))
              tagList("\u274C  Your answer: ", tags$strong(my_ans),
                      "  |  Correct: ", tags$strong(q$correct), " — ", q$opts[[q$correct]])
            else
              tagList("\u274C  No answer submitted. Correct: ",
                      tags$strong(q$correct), " — ", q$opts[[q$correct]])
          ),
          div(class = "explain-box", q$explain)
        )
      }
    )
  })

  observeEvent(input$student_prev_btn, {
    req(rv$authed)
    if (rv$my_q > 1L) rv$my_q <- rv$my_q - 1L
  })

  observeEvent(input$student_next_btn, {
    req(rv$authed)
    if (rv$my_q < length(isolate(questions_r()))) rv$my_q <- rv$my_q + 1L
  })

  observeEvent(input$submit_ans, {
    req(rv$authed)
    qs <- isolate(state_r())
    sp <- isTRUE(as.logical(qs$self_paced[1]))
    qnum <- if (sp)
      isolate(rv$my_q)
    else
      max(1L, min(as.integer(qs$current_q[1] %||% 1L), length(isolate(questions_r()))))
    if (!sp && as.logical(qs$revealed[1])) {
      showNotification("Answer already revealed — too late!", type = "warning"); return()
    }
    ltr <- input$submit_ans
    if (!ltr %in% c("A", "B", "C", "D")) return()
    tryCatch(
      db_exec(
        "INSERT INTO quiz_responses(user_id, q_num, answer)
         VALUES(?,?,?) ON CONFLICT(user_id, q_num) DO UPDATE SET answer=excluded.answer;",
        list(rv$user_id, as.integer(qnum), ltr)),
      error = function(e) showNotification(paste("Error:", e$message), type = "error")
    )
  })

  # ── Leaderboard / display panel ───────────────────────────────────────────────
  output$display_panel <- renderUI({
    req(rv$authed)
    qs  <- state_r()
    rev <- as.logical(qs$revealed[1])

    tagList(
      fluidRow(
        column(5,
          tags$h5("Responses in"),
          div(class = "big-count", textOutput("resp_count", inline = TRUE)),
          tags$p(style = "color:#888;", "students answered this question")
        ),
        column(7,
          if (rev) tagList(
            tags$h5("Answer Distribution"),
            plotOutput("dist_plot", height = "220px")
          ) else
            div(style = "color:#aaa; padding:40px 0; text-align:center;",
                "\u23F3  Distribution shown after reveal")
        )
      ),
      tags$hr(),
      tags$h5("Leaderboard"),
      DT::DTOutput("leaderboard_tbl")
    )
  })

  output$resp_count <- renderText({
    qs   <- state_r()
    resp <- responses_r()
    sum(resp$q_num == qs$current_q[1])
  })

  output$dist_plot <- renderPlot({
    qs   <- state_r(); qnum <- qs$current_q[1]
    resp <- responses_r()
    q    <- questions_r()[[qnum]]
    resp_q <- resp[resp$q_num == qnum, , drop = FALSE]

    counts <- data.frame(
      ltr   = names(q$opts),
      label = paste0(names(q$opts), ": ", substr(unname(q$opts), 1, 40)),
      n     = vapply(names(q$opts), function(x) sum(resp_q$answer == x), integer(1)),
      stringsAsFactors = FALSE
    )
    counts$correct <- counts$ltr == q$correct
    counts$label   <- factor(counts$label, levels = counts$label)

    ggplot(counts, aes(x = label, y = n, fill = correct)) +
      geom_col(alpha = 0.9, width = 0.6) +
      geom_text(aes(label = n), vjust = -0.4, size = 5, fontface = "bold") +
      scale_fill_manual(values = c("FALSE" = "#adb5bd", "TRUE" = "#2d6a4f"),
                        guide = "none") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
      scale_x_discrete(labels = function(x)
        vapply(x, function(s) paste(strwrap(s, 22), collapse="\n"), character(1))) +
      labs(x = NULL, y = "# responses",
           subtitle = paste0("Correct: ", q$correct, " \u2014 ", q$opts[[q$correct]])) +
      theme_minimal(base_size = 13) +
      theme(panel.grid.major.x = element_blank(),
            plot.subtitle = element_text(color = "#2d6a4f", face = "bold"))
  })

  output$leaderboard_tbl <- DT::renderDT({
    responses_r()
    sc <- get_scores(questions_r())
    if (!nrow(sc))
      return(data.frame(Message = "No answers submitted yet."))
    sc |>
      dplyr::mutate(Rank = dplyr::row_number()) |>
      dplyr::select(Rank, Name = display_name, `Correct` = score)
  }, rownames = FALSE,
     options  = list(dom = "t", pageLength = 40,
                     order = list(list(0L, "asc"))))

  # ── Submit Question panel (all users) ────────────────────────────────────────
  output$submit_q_panel <- renderUI({
    req(rv$authed)
    div(style = "max-width:660px; padding:16px 0;",
      tags$h4("Submit a Question"),
      tags$p(style = "color:#555; font-size:0.9em;",
             if (rv$is_admin)
               "As admin your question will be added to the bank immediately."
             else
               "Your suggestion will be reviewed by the instructor before it goes live."),
      wellPanel(style = "padding:14px;",
        fluidRow(
          column(6, textInput("sq_topic",   "Topic",   placeholder = "e.g. Fiscal Policy")),
          column(6, selectInput("sq_correct", "Correct answer", choices = c("A","B","C","D")))
        ),
        textAreaInput("sq_text", "Question text", rows = 3, width = "100%",
                      placeholder = "Full question text\u2026"),
        fluidRow(
          column(6, textInput("sq_opt_a", "Option A", placeholder = "Option A text")),
          column(6, textInput("sq_opt_b", "Option B", placeholder = "Option B text"))
        ),
        fluidRow(
          column(6, textInput("sq_opt_c", "Option C", placeholder = "Option C text")),
          column(6, textInput("sq_opt_d", "Option D", placeholder = "Option D text"))
        ),
        textAreaInput("sq_explain", "Explanation (optional)", rows = 2, width = "100%",
                      placeholder = "Why is the correct answer correct?"),
        actionButton("sq_submit_btn",
                     if (rv$is_admin) "Add to quiz" else "Submit for review",
                     class = "btn-primary btn-sm"),
        uiOutput("sq_feedback_ui")
      )
    )
  })

  output$sq_feedback_ui <- renderUI(NULL)

  observeEvent(input$sq_submit_btn, {
    req(rv$authed)
    fields <- list(
      topic   = trimws(input$sq_topic   %||% ""),
      text    = trimws(input$sq_text    %||% ""),
      opt_a   = trimws(input$sq_opt_a   %||% ""),
      opt_b   = trimws(input$sq_opt_b   %||% ""),
      opt_c   = trimws(input$sq_opt_c   %||% ""),
      opt_d   = trimws(input$sq_opt_d   %||% ""),
      correct = input$sq_correct        %||% "A",
      explain = trimws(input$sq_explain %||% "")
    )
    empty <- names(Filter(Negate(nzchar), fields[c("topic","text","opt_a","opt_b","opt_c","opt_d")]))
    if (length(empty)) {
      output$sq_feedback_ui <- renderUI(
        tags$p(style = "color:red; font-size:0.85em; margin-top:6px;",
               "Missing: ", paste(empty, collapse = ", ")))
      return()
    }
    tryCatch({
      if (rv$is_admin) {
        new_num <- as.integer(
          db_query("SELECT COALESCE(MAX(q_num),0) AS m FROM quiz_questions;")$m[1]) + 1L
        db_exec(
          "INSERT INTO quiz_questions(q_num,topic,text,opt_a,opt_b,opt_c,opt_d,correct,explain)
           VALUES(?,?,?,?,?,?,?,?,?);",
          list(new_num, fields$topic, fields$text,
               fields$opt_a, fields$opt_b, fields$opt_c, fields$opt_d,
               fields$correct, fields$explain))
        output$sq_feedback_ui <- renderUI(
          tags$p(style = "color:green; font-size:0.85em; margin-top:6px;",
                 sprintf("\u2713  Q%d added to quiz: %s", new_num, fields$topic)))
      } else {
        db_exec(
          "INSERT INTO quiz_submissions(user_id,topic,text,opt_a,opt_b,opt_c,opt_d,correct,explain)
           VALUES(?,?,?,?,?,?,?,?,?);",
          list(rv$user_id, fields$topic, fields$text,
               fields$opt_a, fields$opt_b, fields$opt_c, fields$opt_d,
               fields$correct, fields$explain))
        output$sq_feedback_ui <- renderUI(
          tags$p(style = "color:green; font-size:0.85em; margin-top:6px;",
                 "\u2713  Submitted for review. Thanks!"))
      }
    }, error = function(e) {
      output$sq_feedback_ui <- renderUI(
        tags$p(style = "color:red; font-size:0.85em; margin-top:6px;",
               "Error: ", conditionMessage(e)))
    })
  })

  # ── Admin panel ───────────────────────────────────────────────────────────────
  output$admin_panel <- renderUI({
    req(rv$is_admin)
    rv$payout_version
    qs   <- state_r()
    qnum <- max(1L, min(as.integer(qs$current_q[1] %||% 1L), length(questions_r())))
    rev  <- as.logical(qs$revealed[1])
    q    <- questions_r()[[qnum]]
    session_key <- as.integer(qs$session_key[1] %||% 1L)
    payout_release <- get_review_sprint_release(session_key, query = db_query)
    payout_scores <- get_payout_scores(questions_r(), query = db_query)
    payout_correct_total <- if (nrow(payout_scores)) sum(payout_scores$correct_count) else 0L

    tagList(
      tags$h4("Quiz Controls"),
      wellPanel(
        fluidRow(
          column(4,
            tags$p(tags$strong("Question: "), qnum, " / ", length(questions_r())),
            tags$p(tags$strong("Status: "),
                   if (rev) span(style="color:#2d6a4f;", "\u2713 Revealed")
                   else span(style="color:#856404;", "\u23F3 Waiting")),
            tags$br(),
            actionButton("reveal_btn",
              label = if (rev) "Hide Answer" else "Reveal Answer \u2714",
              class = if (rev) "btn-warning btn-lg" else "btn-success btn-lg",
              width = "100%"),
            tags$br(), tags$br(),
            actionButton("start_quiz_btn", "\u25B6  Start Quiz",
              class = "btn-primary btn-lg", width = "100%",
              title = "Clear all responses and restart scoring from Q1")
          ),
          column(4,
            tags$br(),
            actionButton("prev_btn", "\u2190 Previous",
                         class = "btn-default btn-lg", width = "100%",
                         disabled = if (qnum == 1L) "disabled" else NULL),
            tags$br(), tags$br(),
            actionButton("next_btn", "Next \u2192",
                         class = "btn-primary btn-lg", width = "100%",
                         disabled = if (qnum == length(questions_r())) "disabled" else NULL),
            tags$br(), tags$br(),
            selectInput("jump_q", NULL,
              choices  = setNames(
                seq_len(length(questions_r())),
                vapply(questions_r(), function(q) paste0("Q", q$num, " — ", q$topic), character(1))),
              selected = qnum, width = "100%")
          ),
          column(4,
            tags$br(),
            actionButton("self_paced_btn",
              label = if (as.logical(qs$self_paced[1] %||% 0)) "Self-paced: ON \u2713"
                      else "Self-paced: OFF",
              class = if (as.logical(qs$self_paced[1] %||% 0)) "btn-success btn-sm"
                      else "btn-default btn-sm",
              width = "100%",
              title = "When ON, students navigate questions at their own pace"),
            tags$br(), tags$br(),
            actionButton("reset_btn", "Reset All", class = "btn-danger", width = "100%"),
            tags$br(), tags$br(),
            actionButton("reinit_btn", "Fix DB State", class = "btn-warning btn-sm", width = "100%"),
            tags$br(), tags$br(),
            downloadButton("dl_responses", "Download CSV", class = "btn-sm btn-default")
          )
        )
      ),
      wellPanel(
        tags$h5("Review Sprint token payout"),
        tags$p(style = "font-size:.9em;color:#555;",
               "Release one earned-token payout for this quiz session. The release is permanent and cannot be run twice for the same session."),
        if (nrow(payout_release)) {
          div(class = "status-box status-correct",
              sprintf("Released %s at %s: %s earned token%s per correct answer.",
                      payout_release$released_at[1], payout_release$label[1],
                      format(payout_release$tokens_per_correct[1], trim = TRUE),
                      if (payout_release$tokens_per_correct[1] == 1) "" else "s"))
        } else {
          tagList(
            fluidRow(
              column(4,
                numericInput("sprint_token_rate", "Earned tokens per correct answer",
                             value = 0.25, min = 0, step = 0.05, width = "100%")),
              column(5,
                textInput("sprint_payout_label", "Ledger label",
                          value = "Review Sprint", width = "100%")),
              column(3,
                tags$br(),
                actionButton("preview_sprint_payout_btn", "Preview & release",
                             class = "btn-success", width = "100%")
              )
            ),
            tags$p(style = "font-size:.82em;color:#888;margin:0;",
                   sprintf("Current session: %d student%s with answers; %d correct responses in total. Token earnings count toward students' gross earned-token total.",
                           nrow(payout_scores), if (nrow(payout_scores) == 1) "" else "s",
                           payout_correct_total))
          )
        }
      ),
      tags$details(
        tags$summary(
          style = "cursor:pointer; padding:6px 0; list-style:none; user-select:none;",
          div(
            tags$span(style = "font-weight:600; font-size:1.05em;",
                      paste0("Q", qnum, " — ", q$topic)),
            tags$br(),
            tags$span(style = "color:#555; font-size:0.9em; font-weight:400;", q$text)
          )
        ),
        div(style = "padding:10px 0 4px 4px;",
          tags$p(class = "q-text", q$text),
          tags$ul(lapply(names(q$opts), function(ltr) {
            style <- if (ltr == q$correct)
              "color:#155724; font-weight:bold;" else "color:#555;"
            tags$li(style = style,
                    paste0(ltr, ". ", q$opts[[ltr]],
                           if (ltr == q$correct) "  \u2713" else ""))
          })),
          tags$p(class = "explain-box", q$explain),
          tags$br(),
          actionButton("delete_q_btn",
            label = paste0("Delete Q", qnum),
            class = "btn-danger btn-sm")
        )
      ),

      tags$hr(),
      tags$h5("Upload Question Bank"),
      tags$p(style = "font-size:0.9em; color:#555;",
             "CSV columns (in any order): ",
             tags$code("q_num, topic, text, opt_a, opt_b, opt_c, opt_d, correct, explain"),
             ". The ", tags$code("explain"), " column is optional."),
      fileInput("upload_csv", NULL, accept = ".csv",
                placeholder = "Choose CSV file\u2026"),
      uiOutput("upload_preview_ui"),
      tags$p(style = "font-size:0.85em; color:#888;",
             "Loading a new bank resets to Q1 and clears all student responses."),

      short_answer_bank_admin_ui(),

      tags$hr(),
      tags$h5("Pending Submissions"),
      uiOutput("submissions_review_ui"),

      tags$hr(),
    )
  })

  set_state <- function(col, val)
    db_exec(sprintf(
      "UPDATE quiz_state SET %s=?, updated_at=CURRENT_TIMESTAMP WHERE id=1;", col),
      list(val))

  start_new_quiz_session <- function() {
    db_exec("DELETE FROM quiz_responses;")
    db_exec("UPDATE quiz_state
             SET current_q=1, revealed=0,
                 session_key=COALESCE(session_key,0)+1,
                 updated_at=CURRENT_TIMESTAMP
             WHERE id=1;")
    rv$payout_version <- rv$payout_version + 1L
  }

  observeEvent(input$preview_sprint_payout_btn, {
    req(rv$is_admin)
    rate <- suppressWarnings(as.numeric(input$sprint_token_rate %||% NA_real_))
    label <- trimws(input$sprint_payout_label %||% "")
    if (is.na(rate) || rate < 0 || !nzchar(label)) {
      showNotification("Enter a non-negative rate and a ledger label.", type = "error")
      return()
    }
    qs <- isolate(state_r())
    session_key <- as.integer(qs$session_key[1] %||% 1L)
    if (nrow(get_review_sprint_release(session_key, query = db_query))) {
      showNotification("This quiz session has already been released.", type = "warning")
      return()
    }
    scores <- get_payout_scores(isolate(questions_r()), query = db_query)
    if (!nrow(scores)) {
      showNotification("No student answers are available to award.", type = "warning")
      return()
    }
    total <- sum(round(scores$correct_count * rate, 2))
    showModal(modalDialog(
      title = "Release Review Sprint tokens?",
      tags$p(sprintf("%d student%s will receive a total of %s earned token%s for %s.",
                     nrow(scores), if (nrow(scores) == 1) "" else "s",
                     format(total, nsmall = 2, trim = TRUE), if (total == 1) "" else "s", label)),
      tags$p(sprintf("Rate: %s token%s per correct answer. This is a one-time, grade-counting ledger release for quiz session %d.",
                     format(rate, trim = TRUE), if (rate == 1) "" else "s", session_key)),
      DT::DTOutput("sprint_payout_preview"),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_sprint_payout_btn", "Release earned tokens", class = "btn-success")
      ),
      easyClose = FALSE
    ))
    output$sprint_payout_preview <- DT::renderDT({
      preview <- scores |>
        dplyr::mutate(`Earned tokens` = round(correct_count * rate, 2)) |>
        dplyr::select(Student = display_name, Correct = correct_count, `Earned tokens`)
      DT::datatable(preview, rownames = FALSE, options = list(dom = "t", pageLength = 20))
    })
  })

  observeEvent(input$confirm_sprint_payout_btn, {
    req(rv$is_admin)
    rate <- suppressWarnings(as.numeric(input$sprint_token_rate %||% NA_real_))
    label <- trimws(input$sprint_payout_label %||% "")
    if (is.na(rate) || rate < 0 || !nzchar(label)) return()
    qs <- isolate(state_r())
    session_key <- as.integer(qs$session_key[1] %||% 1L)
    result <- tryCatch(
      release_review_sprint(session_key, label, rate, isolate(questions_r()),
                            query = db_query, transaction = dm$db_transaction),
      error = function(e) e
    )
    if (inherits(result, "error")) {
      showNotification(paste("No tokens released:", conditionMessage(result)), type = "error", duration = 8)
      return()
    }
    removeModal()
    rv$payout_version <- rv$payout_version + 1L
    showNotification(sprintf("Released Review Sprint tokens to %d student%s.",
                             nrow(result$scores), if (nrow(result$scores) == 1) "" else "s"), type = "message")
  })

  observeEvent(input$reveal_btn, {
    req(rv$is_admin)
    rev <- as.logical(isolate(state_r())$revealed[1])
    set_state("revealed", if (rev) 0L else 1L)
  })

  observeEvent(input$next_btn, {
    req(rv$is_admin)
    qs <- isolate(state_r())
    if (qs$current_q[1] < length(questions_r()))
      db_exec("UPDATE quiz_state SET current_q=current_q+1, revealed=0,
               updated_at=CURRENT_TIMESTAMP WHERE id=1;")
  })

  observeEvent(input$jump_q, {
    req(rv$is_admin)
    target <- as.integer(input$jump_q)
    if (!is.na(target) && target != isolate(state_r())$current_q[1])
      db_exec("UPDATE quiz_state SET current_q=?, revealed=0,
               updated_at=CURRENT_TIMESTAMP WHERE id=1;", list(target))
  })

  observeEvent(input$prev_btn, {
    req(rv$is_admin)
    qs <- isolate(state_r())
    if (qs$current_q[1] > 1L)
      db_exec("UPDATE quiz_state SET current_q=current_q-1, revealed=0,
               updated_at=CURRENT_TIMESTAMP WHERE id=1;")
  })

  observeEvent(input$delete_q_btn, {
    req(rv$is_admin)
    qs   <- isolate(state_r())
    qnum <- max(1L, min(as.integer(qs$current_q[1] %||% 1L), length(isolate(questions_r()))))
    q    <- isolate(questions_r())[[qnum]]
    showModal(modalDialog(
      title  = paste0("Delete Q", qnum, "?"),
      tags$p("This will permanently remove:"),
      tags$p(tags$strong(q$topic), " — ", q$text),
      tags$p(style = "color:#888; font-size:0.85em;",
             "Student responses for this question are also deleted."),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_delete_q", "Yes, delete it", class = "btn-danger")
      )
    ))
  })

  observeEvent(input$confirm_delete_q, {
    req(rv$is_admin)
    qs   <- isolate(state_r())
    qnum <- max(1L, min(as.integer(qs$current_q[1] %||% 1L), length(isolate(questions_r()))))
    q    <- isolate(questions_r())[[qnum]]
    db_exec("DELETE FROM quiz_questions WHERE q_num=?;", list(q$num))
    db_exec("DELETE FROM quiz_responses  WHERE q_num=?;", list(q$num))
    # step back if we deleted the last question
    new_total <- length(isolate(questions_r())) - 1L
    if (new_total > 0L && qnum > new_total)
      db_exec("UPDATE quiz_state SET current_q=?, revealed=0,
               updated_at=CURRENT_TIMESTAMP WHERE id=1;", list(new_total))
    removeModal()
    showNotification(paste0("Q", qnum, " deleted: ", q$topic), type = "message")
  })

  observeEvent(input$start_quiz_btn, {
    req(rv$is_admin)
    showModal(modalDialog(
      title = "Start Quiz?",
      "This clears all student responses and returns to Q1, giving everyone a fresh score of zero.",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_start_quiz", "Yes, start fresh", class = "btn-primary")
      )
    ))
  })

  observeEvent(input$confirm_start_quiz, {
    req(rv$is_admin)
    start_new_quiz_session()
    removeModal()
    showNotification("Quiz started — all scores reset to zero.", type = "message")
  })

  observeEvent(input$reset_btn, {
    req(rv$is_admin)
    showModal(modalDialog(
      title  = "Reset all quiz responses?",
      "This deletes every student answer and returns to Q1. Cannot be undone.",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_reset", "Yes, reset everything", class = "btn-danger")
      )
    ))
  })

  observeEvent(input$confirm_reset, {
    req(rv$is_admin)
    start_new_quiz_session()
    removeModal()
    showNotification("Responses cleared, reset to Q1.", type = "message")
  })

  output$upload_preview_ui <- renderUI({
    req(rv$is_admin, input$upload_csv)
    result <- tryCatch(
      parse_question_csv(input$upload_csv$datapath),
      error = function(e) e
    )
    if (inherits(result, "error")) {
      tagList(
        tags$p(style = "color:red; font-size:0.9em;",
               icon("circle-xmark"), " ", conditionMessage(result))
      )
    } else {
      tagList(
        tags$p(style = "color:green; font-size:0.9em;",
               icon("circle-check"),
               sprintf(" %d question(s) parsed OK.", nrow(result))),
        actionButton("load_questions_btn", "Load into quiz",
                     class = "btn-warning btn-sm"),
        actionButton("clear_questions_btn", "Restore defaults",
                     class = "btn-sm", style = "margin-left:6px;")
      )
    }
  })

  observeEvent(input$load_questions_btn, {
    req(rv$is_admin, input$upload_csv)
    questions <- tryCatch(
      parse_question_csv(input$upload_csv$datapath),
      error = function(e) NULL
    )
    req(!is.null(questions))
    con <- connect_sqlite(DB_PATH)
    on.exit(DBI::dbDisconnect(con))
    DBI::dbExecute(con, "DELETE FROM quiz_questions;")
    DBI::dbAppendTable(con, "quiz_questions", questions)
    start_new_quiz_session()
    showNotification(sprintf("%d questions loaded. Quiz reset to Q1.", nrow(questions)),
                     type = "message")
  })

  output$submissions_review_ui <- renderUI({
    req(rv$is_admin)
    subs <- submissions_r()
    if (!nrow(subs))
      return(tags$p(style = "color:#888; font-size:0.9em;", "No pending submissions."))
    tagList(lapply(seq_len(nrow(subs)), function(i) {
      s <- subs[i, ]
      wellPanel(style = "padding:10px; margin-bottom:8px;",
        div(style = "display:flex; justify-content:space-between; align-items:baseline;",
          tags$strong(s$topic),
          tags$span(style = "color:#888; font-size:0.82em;",
                    paste0(s$user_id, " \u2022 ", substr(s$submitted_at, 1, 16)))
        ),
        tags$p(style = "margin:6px 0 4px;", s$text),
        tags$ul(style = "margin:0 0 6px; padding-left:18px;",
          lapply(c("A","B","C","D"), function(ltr) {
            val <- s[[paste0("opt_", tolower(ltr))]]
            ok  <- ltr == s$correct
            tags$li(style = if (ok) "color:#155724; font-weight:bold;" else "color:#555;",
                    paste0(ltr, ". ", val, if (ok) "  \u2713" else ""))
          })
        ),
        if (nzchar(s$explain %||% ""))
          tags$p(class = "explain-box", style = "margin-bottom:8px;", s$explain),
        div(style = "display:flex; gap:8px;",
          actionButton("approve_sub", "Approve",
            class   = "btn-success btn-sm",
            onclick = sprintf("Shiny.setInputValue('approve_sub',%d,{priority:'event'})", s$sub_id)),
          actionButton("reject_sub", "Reject",
            class   = "btn-danger btn-sm",
            onclick = sprintf("Shiny.setInputValue('reject_sub',%d,{priority:'event'})", s$sub_id))
        )
      )
    }))
  })

  observeEvent(input$approve_sub, {
    req(rv$is_admin)
    id  <- as.integer(input$approve_sub)
    sub <- db_query("SELECT * FROM quiz_submissions WHERE sub_id=?;", list(id))
    if (!nrow(sub)) return()
    new_num <- as.integer(
      db_query("SELECT COALESCE(MAX(q_num),0) AS m FROM quiz_questions;")$m[1]) + 1L
    tryCatch({
      db_exec(
        "INSERT INTO quiz_questions(q_num,topic,text,opt_a,opt_b,opt_c,opt_d,correct,explain)
         VALUES(?,?,?,?,?,?,?,?,?);",
        list(new_num, sub$topic, sub$text,
             sub$opt_a, sub$opt_b, sub$opt_c, sub$opt_d,
             sub$correct, sub$explain %||% ""))
      db_exec("UPDATE quiz_submissions SET status='approved' WHERE sub_id=?;", list(id))
      showNotification(sprintf("Q%d approved: %s", new_num, sub$topic), type = "message")
    }, error = function(e) showNotification(paste("Error:", e$message), type = "error"))
  })

  observeEvent(input$reject_sub, {
    req(rv$is_admin)
    id <- as.integer(input$reject_sub)
    db_exec("UPDATE quiz_submissions SET status='rejected' WHERE sub_id=?;", list(id))
    showNotification("Submission rejected.", type = "warning")
  })

  observeEvent(input$clear_questions_btn, {
    req(rv$is_admin)
    db_exec("DELETE FROM quiz_questions;")
    start_new_quiz_session()
    showNotification("Restored default questions. Quiz reset to Q1.", type = "message")
  })

  observeEvent(input$save_alias_btn, {
    req(rv$user_id)
    a <- trimws(input$alias_input %||% "")
    if (!nzchar(a)) { showNotification("Name cannot be blank.", type = "warning"); return() }
    db_exec("INSERT OR REPLACE INTO quiz_aliases(user_id, alias) VALUES(?, ?);",
            list(rv$user_id, a))
    rv$alias <- a
    showNotification(paste0("Leaderboard name set to: ", a), type = "message")
  })

  observeEvent(input$self_paced_btn, {
    req(rv$is_admin)
    sp <- isTRUE(as.logical(isolate(state_r())$self_paced[1]))
    set_state("self_paced", if (sp) 0L else 1L)
    showNotification(if (sp) "Sync mode: instructor controls pacing."
                     else "Self-paced mode: students navigate independently.",
                     type = "message")
  })

  observeEvent(input$reinit_btn, {
    req(rv$is_admin)
    ensure_state()
    showNotification("DB state reinitialized — quiz is back at Q1.", type = "message")
  })


  output$dl_responses <- downloadHandler(
    filename = function() paste0("quiz_responses_", Sys.Date(), ".csv"),
    content  = function(file) {
      write.csv(db_query("
        SELECT u.display_name AS student, qr.q_num, qr.answer, qr.submitted_at
        FROM quiz_responses qr JOIN users u ON qr.user_id = u.user_id
        ORDER BY qr.q_num, qr.submitted_at;"),
        file, row.names = FALSE)
    }
  )
}

shinyApp(ui, server)
