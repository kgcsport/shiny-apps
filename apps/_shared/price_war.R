# The classic Prisoner's Dilemma uses the same payoff matrix and pairing,
# with independent tables and a different active-game id.
coordination_sql <- function(sql, game) {
  if (identical(game, "prisoners_dilemma")) sub("price_war_", "prisoners_dilemma_", sql, fixed = TRUE)
  else sql
}
coordination_choice_label <- function(action, game) {
  if (identical(game, "prisoners_dilemma")) {
    action[action == "High"] <- "Cooperate"
    action[action == "Low"] <- "Defect"
  }
  action
}
coordination_pair_labels <- function(pair, game) {
  if (identical(game, "prisoners_dilemma")) chartr("HL", "CD", pair) else pair
}

# Price War: the tables and the student's moves, with no screens. The Price
# War app and the fast student page both load this, so a move means the same
# thing in both. `q` reads and `x` writes the shared database; each caller
# passes its own.

price_war_schema <- function(x) {
  # Price War never reads or writes Bonus Pot's legacy coordination tables.
  x("CREATE TABLE IF NOT EXISTS price_war_rounds(
  course TEXT NOT NULL, section TEXT NOT NULL, round INTEGER NOT NULL,
  status TEXT NOT NULL DEFAULT 'pending', pd_scale REAL NOT NULL DEFAULT .1,
  hh_a REAL NOT NULL DEFAULT 3, hh_b REAL NOT NULL DEFAULT 3,
  hl_a REAL NOT NULL DEFAULT 0, hl_b REAL NOT NULL DEFAULT 5,
  lh_a REAL NOT NULL DEFAULT 5, lh_b REAL NOT NULL DEFAULT 0,
  ll_a REAL NOT NULL DEFAULT 1, ll_b REAL NOT NULL DEFAULT 1,
  updated_at TEXT DEFAULT CURRENT_TIMESTAMP,
  PRIMARY KEY(course,section,round));")
  x("CREATE TABLE IF NOT EXISTS price_war_submissions(
  course TEXT NOT NULL, section TEXT NOT NULL, round INTEGER NOT NULL,
  user_id TEXT NOT NULL, display_name TEXT, action TEXT NOT NULL,
  submitted_at TEXT DEFAULT CURRENT_TIMESTAMP,
  PRIMARY KEY(course,section,round,user_id));")
  x("CREATE TABLE IF NOT EXISTS price_war_payouts(
  course TEXT NOT NULL, section TEXT NOT NULL, round INTEGER NOT NULL,
  user_id TEXT NOT NULL, payout REAL NOT NULL, created_at TEXT DEFAULT CURRENT_TIMESTAMP,
  PRIMARY KEY(course,section,round,user_id));")
  invisible(NULL)
}

pair_code_counts <- function(actions) {
  actions <- as.character(actions)
  actions <- actions[actions %in% c("High", "Low")]
  actions <- actions[seq_len(length(actions) - length(actions) %% 2L)]
  codes <- if (length(actions)) paste0(substr(actions[seq(1L, length(actions), by=2L)], 1L, 1L), substr(actions[seq(2L, length(actions), by=2L)], 1L, 1L)) else character()
  totals <- table(factor(codes, levels=c("HH", "HL", "LH", "LL")))
  data.frame(pair=names(totals), count=as.integer(totals), stringsAsFactors=FALSE)
}

# Whether Price War is the game started for this class, and its latest round.
price_war_game_state <- function(q, course, section, game = "price_war") {
  scope <- paste0(tolower(trimws(course)), "::", tolower(trimws(section)))
  active_row <- tryCatch(q("SELECT active_game FROM scope_arcade_state WHERE scope_key=?;",list(scope)),error=function(e)data.frame())
  r <- if (nzchar(course) && nzchar(section)) q("SELECT * FROM price_war_rounds WHERE course=? AND section=? ORDER BY round DESC LIMIT 1;",list(course,section)) else data.frame()
  list(active=nrow(active_row) && identical(active_row$active_game[1],game), round=r)
}
# The choice this player has saved for the latest round: "High", "Low" or "".
price_war_my_choice <- function(q, course, section, round, uid) {
  saved <- q("SELECT action FROM price_war_submissions WHERE course=? AND section=? AND round=? AND user_id=? LIMIT 1;",list(course,section,round,uid))
  if (nrow(saved)) as.character(saved$action[1]) else ""
}
# Pair counts for a round, in the order choices came in.
price_war_pair_counts <- function(q, course, section, round)
  pair_code_counts(q("SELECT action FROM price_war_submissions WHERE course=? AND section=? AND round=? ORDER BY submitted_at,user_id;",list(course,section,round))$action)

# Play High or Low, or change an earlier choice, while the round is open.
# Returns NULL when nothing is open to play in; otherwise the message to show.
price_war_play <- function(q, x, course, section, uid, name, action, game = "price_war", expected_round = NULL) {
  if (!action %in% c("High", "Low")) return(NULL)
  state <- price_war_game_state(q, course, section, game); r <- state$round
  if(!state$active || !nrow(r) || r$status[1]!="open" ||
     (!is.null(expected_round) && !isTRUE(expected_round == r$round[1]))) return(NULL)
  x("INSERT INTO price_war_submissions(course,section,round,user_id,display_name,action,submitted_at) VALUES(?,?,?,?,?,?,CURRENT_TIMESTAMP) ON CONFLICT(course,section,round,user_id) DO UPDATE SET action=excluded.action,submitted_at=CURRENT_TIMESTAMP;",list(course,section,r$round[1],uid,name,action))
  paste0("You have played ", coordination_choice_label(action, game), ". You can change or withdraw until the round closes.")
}
# Take back this player's own choice while the round is open.
price_war_withdraw <- function(q, x, course, section, uid, game = "price_war", expected_round = NULL) {
  state <- price_war_game_state(q, course, section, game); r <- state$round
  if(!state$active || !nrow(r) || r$status[1]!="open" ||
     (!is.null(expected_round) && !isTRUE(expected_round == r$round[1]))) return(NULL)
  removed <- x("DELETE FROM price_war_submissions WHERE course=? AND section=? AND round=? AND user_id=?;",list(course,section,r$round[1],uid))
  if (removed) "Your choice has been withdrawn." else "You have not yet played."
}
