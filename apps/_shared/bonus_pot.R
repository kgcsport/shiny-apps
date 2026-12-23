# The existing Bonus Pot has one current round. Record its course for each
# legacy round/section key so repeated section names cannot share a pot.
bonus_owner_schema <- function(con) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS olig_round_owners (
    round INTEGER NOT NULL, section_key TEXT NOT NULL, course_key TEXT NOT NULL,
    PRIMARY KEY(round, section_key));")
}
bonus_round_cents <- function(value) round(as.numeric(value) + 1e-9, 2)
bonus_scope_key <- function(value) tolower(trimws(as.character(value)))
bonus_value <- function(value, default) {
  if (!length(value) || is.na(value[1]) || !nzchar(as.character(value[1]))) default else value[1]
}
bonus_owner <- function(q, round, section) {
  owner <- q("SELECT course_key FROM olig_round_owners WHERE round=? AND section_key=?;",
             list(round, bonus_scope_key(section)))
  bonus_value(owner$course_key, "")
}
bonus_claim_round <- function(q, x, round, course, section) {
  course_key <- bonus_scope_key(course)
  section_key <- bonus_scope_key(section)
  if (!nzchar(course_key) || !nzchar(section_key)) return(FALSE)
  owner <- bonus_owner(q, round, section)
  if (nzchar(owner)) return(identical(owner, course_key))

  # Never assign old rows with unknown or conflicting course ownership.
  legacy <- q("SELECT DISTINCT lower(trim(coalesce(u.course,''))) AS course_key
    FROM (
      SELECT user_id FROM olig_submissions WHERE round=? AND COALESCE(game,'bonus')='bonus'
        AND (lower(trim(section))=? OR section IS NULL)
      UNION
      SELECT user_id FROM olig_payouts WHERE round=? AND game='bonus'
        AND (lower(trim(section))=? OR section IS NULL)
    ) records LEFT JOIN users u USING(user_id);", list(round, section_key, round, section_key))
  if (any(legacy$course_key != course_key)) return(FALSE)
  x("INSERT INTO olig_round_owners(round,section_key,course_key) VALUES(?,?,?);",
    list(round, section_key, course_key))
  TRUE
}

# Use a single connection and reserve the SQLite writer before inspecting
# the round. Closing a round therefore cannot race a successful submission.
bonus_transaction <- function(con, work) {
  q <- function(sql, params = NULL) {
    if (is.null(params)) DBI::dbGetQuery(con, sql) else DBI::dbGetQuery(con, sql, params = params)
  }
  x <- function(sql, params = NULL) {
    if (is.null(params)) DBI::dbExecute(con, sql) else DBI::dbExecute(con, sql, params = params)
  }
  x("BEGIN IMMEDIATE;")
  committed <- FALSE
  on.exit(if (!committed) x("ROLLBACK;"), add = TRUE)
  result <- work(q, x)
  x("COMMIT;")
  committed <- TRUE
  result
}

bonus_denom_mode <- function(round) {
  mode <- bonus_scope_key(bonus_value(round$denominator_mode, ""))
  if (mode %in% c("section", "submitters", "threshold")) return(mode)
  if (isTRUE(as.integer(bonus_value(round$use_section_size, 1L)) == 1L)) "section" else "submitters"
}
bonus_balance <- function(q, uid) {
  balance <- q("SELECT COALESCE(SUM(amount),0) balance FROM token_ledger WHERE user_id=?;", list(uid))
  bonus_value(balance$balance, 0)
}
bonus_round_terms <- function(round) {
  multiplier <- as.numeric(bonus_value(round$bonus_multiplier, 1.5))
  list(structure = as.character(bonus_value(round$pool_structure, "shared_pot")),
       multiplier = multiplier, cap = as.numeric(bonus_value(round$contrib_cap, 0)),
       mode = bonus_denom_mode(round),
       threshold = max(0, as.numeric(bonus_value(round$denominator_threshold, 0))),
       open_multiplier = as.numeric(bonus_value(round$open_multiplier, multiplier)),
       commitment_multiplier = as.numeric(bonus_value(round$commitment_multiplier, multiplier)),
       entry_cost = max(0, as.numeric(bonus_value(round$commitment_entry_cost, 3))),
       min_contribution = max(0, as.numeric(bonus_value(round$commitment_min_contribution, 0))),
       allow_exit = as.integer(bonus_value(round$allow_exit, 1L)) == 1L)
}

bonus_save_choice <- function(con, course, section, uid, name, expected_round, contribution, club = NULL,
                              scope = NULL, require_owner = TRUE, allow_other_game = FALSE) {
  rejected <- function(message) list(ok = FALSE, message = message)
  bonus_transaction(con, function(q, x) {
    round <- q("SELECT * FROM olig_settings WHERE id=1;")
    live_section <- bonus_value(round$section, "")
    id <- bonus_value(round$current_round, 0L)
    owner <- bonus_owner(q, id, live_section)
    if ((require_owner || nzchar(owner)) && !identical(owner, bonus_scope_key(course)))
      return(rejected("Bonus Pot is not active for this course."))
    if (nzchar(live_section) && !identical(bonus_scope_key(live_section), bonus_scope_key(section)))
      return(rejected("Bonus Pot is not active for this section."))
    if (!allow_other_game) {
      key <- if (is.null(scope)) paste(bonus_scope_key(course), bonus_scope_key(section), sep = "::") else scope
      state <- q("SELECT active_game FROM scope_arcade_state WHERE scope_key=?;", list(key))
      active <- bonus_value(state$active_game, "")
      if (nzchar(active) && !identical(active, "bonus_pot"))
        return(rejected("Bonus Pot is not active in the selected class section."))
    }
    if (!is.numeric(expected_round) || length(expected_round) != 1L || !isTRUE(expected_round == id) ||
        !identical(bonus_value(round$current_game, ""), "bonus") ||
        !identical(bonus_value(round$round_status, ""), "open"))
      return(rejected("This Bonus Pot round is not open for submissions."))

    terms <- bonus_round_terms(round)
    balance <- bonus_balance(q, uid)
    amount <- if (is.numeric(contribution) && length(contribution) == 1L) bonus_round_cents(contribution) else NA_real_
    if (!is.finite(amount) || amount < 0) return(rejected("Enter a nonnegative contribution."))
    entry <- 0
    if (identical(terms$structure, "club_choice")) {
      if (!is.character(club) || length(club) != 1L || !club %in% c("open", "commitment", "exit") ||
          (club == "exit" && (!terms$allow_exit || amount != 0)) ||
          (club == "commitment" && amount < terms$min_contribution))
        return(rejected("Choose a permitted club and valid contribution."))
      if (club == "commitment") entry <- terms$entry_cost
    } else {
      if (terms$cap > 0 && amount > terms$cap + 1e-9)
        return(rejected(sprintf("Contribution exceeds the cap of %.1f participation tokens.", terms$cap)))
      club <- "open"
    }
    if (entry + amount > balance + 1e-9) return(rejected("Not enough participation tokens."))
    changed <- x("INSERT INTO olig_submissions(round,user_id,display_name,game,contribute,section,club_choice,entry_cost,starting_balance,created_at)
      VALUES(?,?,?,'bonus',?,?,?,?,?,CURRENT_TIMESTAMP)
      ON CONFLICT(round,user_id) DO UPDATE SET display_name=excluded.display_name,contribute=excluded.contribute,
        section=excluded.section,club_choice=excluded.club_choice,entry_cost=excluded.entry_cost,
        starting_balance=excluded.starting_balance,created_at=excluded.created_at
      WHERE olig_submissions.game='bonus' AND
        (olig_submissions.section IS NULL OR lower(trim(olig_submissions.section))=lower(trim(excluded.section)));",
      list(id, uid, name, amount, live_section, club, entry, balance))
    if (changed == 0L) return(rejected("This round number is already used for another game or section."))
    list(ok = TRUE, message = if (terms$structure == "club_choice") "Club choice saved."
      else sprintf("Saved %.2f participation tokens. You can change your contribution until the round closes.", amount))
  })
}

bonus_enrolled <- function(q, course, section) {
  q("SELECT user_id FROM users WHERE lower(trim(section))=? AND COALESCE(active,1)=1
      AND COALESCE(is_admin,0)=0 AND COALESCE(is_demo,0)=0 AND (?='' OR lower(trim(course))=?);",
    list(bonus_scope_key(section), bonus_scope_key(course), bonus_scope_key(course)))
}

bonus_share_terms <- function(round, contributions, roster_size) {
  terms <- bonus_round_terms(round)
  eligible <- contributions >= terms$threshold
  denominator <- if (terms$mode == "threshold") sum(eligible) else
    if (terms$mode == "section" && !is.na(roster_size) && roster_size > 0) roster_size else length(contributions)
  share <- if (denominator > 0) terms$multiplier * sum(contributions) / denominator else 0
  list(eligible = eligible, denominator = denominator, share = share)
}
