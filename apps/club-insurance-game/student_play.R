# Shared by the Shiny game and Student Lite. Both use the same SQLite rows.
risk_insurance_schema <- function(x) {
  x("CREATE TABLE IF NOT EXISTS risk_insurance_rounds(
   course TEXT NOT NULL, section TEXT NOT NULL, round INTEGER NOT NULL,
   status TEXT NOT NULL DEFAULT 'draft', loss_type TEXT NOT NULL DEFAULT 'percent',
   loss_value REAL NOT NULL DEFAULT 0.2, probability REAL NOT NULL DEFAULT 0.5,
   premium_rate REAL NOT NULL DEFAULT 0.5, apply_tokens INTEGER NOT NULL DEFAULT 1,
   settle_seed INTEGER NOT NULL DEFAULT 1, created_by TEXT,
   created_at TEXT DEFAULT CURRENT_TIMESTAMP, updated_at TEXT DEFAULT CURRENT_TIMESTAMP,
   PRIMARY KEY(course,section,round));")
  x("CREATE TABLE IF NOT EXISTS risk_insurance_choices(
   course TEXT NOT NULL, section TEXT NOT NULL, round INTEGER NOT NULL,
   user_id TEXT NOT NULL, display_name TEXT, starting_balance REAL NOT NULL,
   loss_amount REAL NOT NULL, posted_premium REAL NOT NULL, max_premium REAL NOT NULL,
   purchased INTEGER NOT NULL, submitted_at TEXT DEFAULT CURRENT_TIMESTAMP,
   PRIMARY KEY(course,section,round,user_id));")
  x("CREATE TABLE IF NOT EXISTS risk_insurance_outcomes(
   id INTEGER PRIMARY KEY AUTOINCREMENT, course TEXT NOT NULL, section TEXT NOT NULL,
   round INTEGER NOT NULL, user_id TEXT NOT NULL, display_name TEXT,
   shocked INTEGER NOT NULL, premium_debit REAL NOT NULL DEFAULT 0,
   loss_debit REAL NOT NULL DEFAULT 0, indemnity_credit REAL NOT NULL DEFAULT 0,
   net_change REAL NOT NULL DEFAULT 0, end_balance REAL,
   premium_ledger_id INTEGER, loss_ledger_id INTEGER, indemnity_ledger_id INTEGER,
   settled_at TEXT DEFAULT CURRENT_TIMESTAMP,
   UNIQUE(course,section,round,user_id));")
}

risk_format_tokens <- function(amount) sub("\\.?0+$", "", sprintf("%.2f", round_tokens(amount)))

risk_latest_round <- function(q, course, section) {
  if (!nzchar(course) || !nzchar(section)) return(data.frame())
  q("SELECT * FROM risk_insurance_rounds WHERE lower(course)=lower(?) AND lower(section)=lower(?)
     ORDER BY round DESC LIMIT 1;", list(course, section))
}

risk_my_choice <- function(q, round, uid) {
  q("SELECT * FROM risk_insurance_choices WHERE lower(course)=lower(?) AND lower(section)=lower(?)
     AND round=? AND lower(user_id)=lower(?);",
    list(round$course[1], round$section[1], round$round[1], uid))
}

risk_balance <- function(q, uid) {
  round_tokens(q("SELECT COALESCE(SUM(amount),0) b FROM token_ledger WHERE lower(user_id)=lower(?);",
                 list(uid))$b[1])
}

risk_terms <- function(q, round, uid) {
  balance <- risk_balance(q, uid)
  loss <- insurance_loss(balance, round$loss_type[1], round$loss_value[1])
  list(balance = balance, loss = loss, premium = insurance_premium(loss, round$premium_rate[1]))
}

risk_save_choice <- function(q, x, course, section, uid, name, expected_round, max_premium, is_active) {
  # Serialize with the instructor's close and the other balance writers.
  # A form from an earlier round must never submit into the next one.
  x("BEGIN IMMEDIATE;")
  committed <- FALSE
  on.exit(if (!committed) x("ROLLBACK;"), add = TRUE)
  r <- risk_latest_round(q, course, section)
  if (!is_active() || !nrow(r) || r$status[1] != "open" ||
      !is.numeric(expected_round) || length(expected_round) != 1L ||
      !isTRUE(expected_round == r$round[1]))
    return(list(ok = FALSE, message = "This round is not open."))
  terms <- risk_terms(q, r, uid)
  wtp <- if (is.numeric(max_premium) && length(max_premium) == 1L) round_tokens(max_premium) else NA_real_
  if (!is.finite(wtp) || wtp < 0 || wtp > terms$loss + 0.005)
    return(list(ok = FALSE, message = paste0("Enter a maximum premium from 0 to ", risk_format_tokens(terms$loss), ".")))
  buy <- as.integer(insurance_purchase(wtp, terms$premium))
  x("INSERT INTO risk_insurance_choices(course,section,round,user_id,display_name,starting_balance,
       loss_amount,posted_premium,max_premium,purchased,submitted_at)
     VALUES(?,?,?,?,?,?,?,?,?,?,CURRENT_TIMESTAMP)
     ON CONFLICT(course,section,round,user_id) DO UPDATE SET display_name=excluded.display_name,
       starting_balance=excluded.starting_balance,loss_amount=excluded.loss_amount,
       posted_premium=excluded.posted_premium,max_premium=excluded.max_premium,
       purchased=excluded.purchased,submitted_at=CURRENT_TIMESTAMP;",
    list(r$course[1], r$section[1], r$round[1], uid, name, terms$balance, terms$loss, terms$premium, wtp, buy))
  x("COMMIT;")
  committed <- TRUE
  list(ok = TRUE, message = if (buy) paste0("Saved. You buy full insurance for ",
    risk_format_tokens(terms$premium), " tokens.") else "Saved. You remain uninsured at the posted price.")
}
