# Review Quiz: the built-in questions, the quiz tables, question loading,
# scoring and the student's moves, with no screens. The Review Quiz app and
# the fast student page both load this, so an answer means the same thing in
# both. `query` reads and `exec` writes the shared database; each caller
# passes its own.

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
    explain = "GDP doubled in 20 years. The Rule of 70 gives about 3.5% per year (70 ÷ 20). The exact compound annual growth rate is about 3.53%."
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


review_quiz_ensure_state <- function(exec) {
  exec("INSERT OR REPLACE INTO quiz_state(id, current_q, revealed, self_paced, session_key)
    SELECT 1,
      COALESCE((SELECT current_q  FROM quiz_state WHERE id=1), 1),
      COALESCE((SELECT revealed   FROM quiz_state WHERE id=1), 0),
      COALESCE((SELECT self_paced FROM quiz_state WHERE id=1), 0),
      COALESCE((SELECT session_key FROM quiz_state WHERE id=1), 1);")
}

review_quiz_schema <- function(exec) {
  exec("CREATE TABLE IF NOT EXISTS quiz_state (
    id         INTEGER PRIMARY KEY CHECK(id = 1),
    current_q  INTEGER DEFAULT 1,
    revealed   INTEGER DEFAULT 0,
    self_paced INTEGER DEFAULT 0,
    session_key INTEGER DEFAULT 1,
    updated_at TEXT    DEFAULT (CURRENT_TIMESTAMP)
  );")
  tryCatch(
    exec("ALTER TABLE quiz_state ADD COLUMN self_paced INTEGER DEFAULT 0;"),
    error = function(e) NULL
  )
  tryCatch(
    exec("ALTER TABLE quiz_state ADD COLUMN session_key INTEGER DEFAULT 1;"),
    error = function(e) NULL
  )
  exec("CREATE TABLE IF NOT EXISTS quiz_responses (
    response_id  INTEGER PRIMARY KEY AUTOINCREMENT,
    user_id      TEXT    NOT NULL,
    q_num        INTEGER NOT NULL,
    answer       TEXT    NOT NULL,
    submitted_at TEXT    DEFAULT (CURRENT_TIMESTAMP),
    UNIQUE(user_id, q_num)
  );")

  exec("CREATE TABLE IF NOT EXISTS quiz_aliases (
    user_id TEXT PRIMARY KEY,
    alias   TEXT NOT NULL
  );")

  exec("CREATE TABLE IF NOT EXISTS quiz_questions (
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

  exec("CREATE TABLE IF NOT EXISTS quiz_submissions (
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
  review_quiz_ensure_state(exec)
  invisible(NULL)
}

# Questions from the database if any have been uploaded, else the built-in ones.
review_quiz_questions <- function(query) {

  rows <- query("SELECT * FROM quiz_questions ORDER BY q_num;")
  if (!nrow(rows)) return(QUESTIONS_DEFAULT)
  lapply(seq_len(nrow(rows)), function(i) {
    r <- rows[i, ]
    list(
      num     = as.integer(r$q_num),
      topic   = r$topic,
      text    = r$text,
      opts    = c(A = r$opt_a, B = r$opt_b, C = r$opt_c, D = r$opt_d),
      correct = r$correct,
      explain = if (is.null(r$explain) || is.na(r$explain)) "" else r$explain
    )
  })
}

review_quiz_state <- function(query)
  query("SELECT current_q, revealed, self_paced, session_key FROM quiz_state WHERE id=1;")

# Each player's number of correct answers, highest first, under the name they
# chose for the leaderboard. `skip` leaves out questions whose answer has not
# been shown yet.
review_quiz_scores <- function(query, questions, skip = integer(0)) {
  resps <- query("
    SELECT qr.user_id,
           COALESCE(qa.alias, u.display_name) AS display_name,
           qr.q_num, qr.answer
    FROM quiz_responses qr
    JOIN users u ON qr.user_id = u.user_id
    LEFT JOIN quiz_aliases qa ON qr.user_id = qa.user_id;")
  empty <- data.frame(user_id=character(), display_name=character(), score=integer())
  resps <- resps[!resps$q_num %in% skip, , drop = FALSE]
  if (!nrow(resps)) return(empty)
  cm <- setNames(
    vapply(questions, `[[`, character(1), "correct"),
    vapply(questions, `[[`, integer(1),   "num"))
  resps$is_correct <- cm[as.character(resps$q_num)] == resps$answer
  players <- unique(resps[, c("user_id", "display_name")])
  players <- players[order(players$user_id, players$display_name, method = "radix"), , drop = FALSE]
  players$score <- vapply(seq_len(nrow(players)), function(i)
    sum(resps$is_correct[resps$user_id == players$user_id[i] & resps$display_name %in% players$display_name[i]], na.rm = TRUE), integer(1))
  players <- players[order(-players$score), , drop = FALSE]
  rownames(players) <- NULL
  players
}

# The question whose answer is still hidden in a live review: the instructor's
# current question until it is revealed. Scores leave it out, so nobody can
# switch answers and watch their score to find the right one. None when the
# quiz is self-paced, where each answer is shown as soon as it is given.
review_quiz_hidden_question <- function(query, questions) {
  state <- review_quiz_state(query)
  if (isTRUE(as.logical(state$self_paced[1])) || isTRUE(as.logical(state$revealed[1]))) return(integer(0))
  questions[[review_quiz_question_number(list(current_q = state$current_q[1], self_paced = 0), length(questions))]]$num
}

# Which question a student is on: the instructor's in a live review, their own
# place when the quiz is self-paced.
review_quiz_question_number <- function(state, n_questions, my_q = 1L) {
  my_q <- suppressWarnings(as.integer(my_q))
  if (length(my_q) != 1L || is.na(my_q)) my_q <- 1L
  current <- suppressWarnings(as.integer(state$current_q[1]))
  if (is.na(current)) current <- 1L
  max(1L, min(if (isTRUE(as.logical(state$self_paced[1]))) my_q else current, n_questions))
}

# A student answers, or in a live review switches their answer, until the
# answer is shown. Self-paced, the answer is shown as soon as they submit, so
# a submitted answer is final.
review_quiz_answer <- function(query, exec, uid, letter, my_q = 1L) {
  state <- review_quiz_state(query)
  self_paced <- isTRUE(as.logical(state$self_paced[1]))
  qnum <- if (self_paced) suppressWarnings(as.integer(my_q)) else review_quiz_question_number(state, length(review_quiz_questions(query)))
  if (!self_paced && as.logical(state$revealed[1]))
    return(list(ok = FALSE, message = "Answer already revealed \u2014 too late!"))
  if (!is.character(letter) || length(letter) != 1L || !letter %in% c("A", "B", "C", "D")) return(list(ok = FALSE, message = ""))
  if (length(qnum) != 1L || is.na(qnum)) return(list(ok = FALSE, message = ""))
  if (self_paced && nrow(query("SELECT 1 FROM quiz_responses WHERE user_id=? AND q_num=?;", list(uid, qnum))))
    return(list(ok = FALSE, message = "You have already answered this question."))
  tryCatch({
    exec(
      "INSERT INTO quiz_responses(user_id, q_num, answer)
       VALUES(?,?,?) ON CONFLICT(user_id, q_num) DO UPDATE SET answer=excluded.answer;",
      list(uid, as.integer(qnum), letter))
    list(ok = TRUE, message = "")
  }, error = function(e) list(ok = FALSE, message = paste("Error:", conditionMessage(e))))
}

review_quiz_set_alias <- function(exec, uid, alias) {
  a <- if (is.character(alias) && length(alias) == 1L && !is.na(alias)) trimws(alias) else ""
  if (!nzchar(a)) return(list(ok = FALSE, message = "Name cannot be blank."))
  exec("INSERT OR REPLACE INTO quiz_aliases(user_id, alias) VALUES(?, ?);", list(uid, a))
  list(ok = TRUE, alias = a, message = paste0("Leaderboard name set to: ", a))
}

# Everything one student may see of the quiz right now. The correct answer and
# its explanation are included only once the answer is shown: after the
# instructor reveals it in a live review, or after the student answers when
# the quiz is self-paced. Scores leave out a live question that has not been
# revealed, so the leaderboard cannot be used to test answers.
review_quiz_student_view <- function(query, uid, my_q = 1L) {
  state <- review_quiz_state(query)
  questions <- review_quiz_questions(query)
  self_paced <- isTRUE(as.logical(state$self_paced[1]))
  qnum <- review_quiz_question_number(state, length(questions), my_q)
  q <- questions[[qnum]]
  mine <- query("SELECT answer FROM quiz_responses WHERE user_id=? AND q_num=?;", list(uid, q$num))
  mine <- if (nrow(mine)) as.character(mine$answer[1]) else NULL
  class_revealed <- isTRUE(as.logical(state$revealed[1]))
  shown <- if (self_paced) !is.null(mine) else class_revealed
  # What the room sees is about the instructor's question, as on the Leaderboard tab.
  room_q <- questions[[review_quiz_question_number(list(current_q = state$current_q[1], self_paced = 0), length(questions))]]
  room <- query("SELECT answer, COUNT(*) AS n FROM quiz_responses WHERE q_num=? GROUP BY answer;", list(room_q$num))
  scores <- review_quiz_scores(query, questions, skip = review_quiz_hidden_question(query, questions))
  alias <- query("SELECT alias FROM quiz_aliases WHERE user_id=?;", list(uid))
  list(n = length(questions), number = qnum, self_paced = self_paced, topic = q$topic, text = q$text, options = as.list(q$opts),
       mine = mine, shown = shown,
       correct = if (shown) q$correct, explain = if (shown) q$explain,
       room = list(number = room_q$num, answered = sum(room$n),
                   counts = if (class_revealed) lapply(names(room_q$opts), function(letter)
                     list(letter = letter, text = unname(room_q$opts[[letter]]), n = sum(room$n[room$answer == letter]), correct = identical(letter, room_q$correct)))),
       alias = if (nrow(alias)) alias$alias[1],
       my_score = sum(scores$score[scores$user_id == uid]),
       leaderboard = lapply(seq_len(nrow(scores)), function(i) list(name = scores$display_name[i], score = scores$score[i], me = identical(scores$user_id[i], uid))))
}
