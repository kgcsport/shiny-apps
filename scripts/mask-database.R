#!/usr/bin/env Rscript
# Make a copy of the Class Job Market database with student identities removed.
#
#   Rscript scripts/mask-database.R <source.sqlite> <masked.sqlite>
#
# The source is only read. The copy keeps every table, row count, grade, bid,
# wage, token amount, date, course and section, so migrations and reports can
# be run against it. In the copy:
#   - every user ID is replaced by a made-up one (student0001@masked.invalid),
#     the same one everywhere that person appears, numbered in random order;
#   - every display name becomes "Student 0001" and so on;
#   - passwords, sign-in sessions and stored secrets are removed;
#   - free text that people typed (notes, feedback, policy topics, exam
#     question text, announcements, file names) is blanked;
#   - policy team names become "Team 1", "Team 2", ...
# Nothing links the made-up IDs back to people: no key is written anywhere.
#
# It then searches every text cell of the copy, in every column of every
# table, for any original user ID, display name or e-mail address, and
# replaces what it finds with [masked]. It lists where it did that (never
# what). A last search must come back empty or the copy is deleted.
#
# Masked is not anonymous. Grades, bids and dates are still there, and someone
# who knows the class could recognise a student from them. Do not commit the
# copy to a repository or post it anywhere public.
suppressPackageStartupMessages({ library(DBI); library(RSQLite) })

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) stop("Usage: Rscript scripts/mask-database.R <source.sqlite> <masked.sqlite>", call. = FALSE)
source_path <- normalizePath(args[1], mustWork = TRUE)
masked_path <- args[2]
if (file.exists(masked_path)) stop("The output file already exists; choose a new name: ", masked_path, call. = FALSE)
if (identical(source_path, normalizePath(masked_path, mustWork = FALSE))) stop("Source and output must be different files.", call. = FALSE)

# Columns that hold a person's ID, a person's name, or text someone typed.
ID_COLUMNS <- c("user_id", "taken_by", "offered_by", "logged_by", "reviewed_by", "approved_by",
                "imported_by", "updated_by", "assigned_by")
NAME_COLUMNS <- c("display_name")
FREE_TEXT_COLUMNS <- c("note", "reason", "rejection_note", "adjustment_note", "general_note", "source_filename",
                       "feedback", "why_matters", "diagnosis", "revision_plan", "uncertainty", "overall_feedback",
                       "next_steps", "topic_interests", "policy_topic", "policy_question", "topic_note",
                       "error", "sync_error", "refund_error", "meta", "reward_payload")
TEAM_COLUMNS <- c("policy_team")
SECRET_KEY_PATTERN <- "secret|salt|token|password|passwd|credential|api_key|oauth"
ANNOUNCEMENT_KEY_PATTERN <- "announcement"

# The work is done on a file with a temporary name. It is given the name you
# asked for only after the final search finds nothing; if anything at all goes
# wrong before that, the temporary file is deleted, so a half-masked copy is
# never left where it could be mistaken for a finished one.
work_path <- paste0(masked_path, ".unfinished")
if (file.exists(work_path)) unlink(work_path)

mask_database <- function() {
# 1. A consistent copy, taken by SQLite itself, safe while the app is running.
src <- dbConnect(SQLite(), source_path, flags = SQLITE_RO)
dbExecute(src, sprintf("VACUUM INTO %s;", dbQuoteString(src, work_path)))
dbDisconnect(src)
con <- dbConnect(SQLite(), work_path)
on.exit(try(dbDisconnect(con), silent = TRUE), add = TRUE)

tables <- setdiff(dbListTables(con), "sqlite_sequence")
# A column holds a person's ID if it is named in ID_COLUMNS or looks like one:
# anything ending in _by, user_id, email or external_id, in any table,
# including tables this script has never heard of.
is_id_column <- function(name) name %in% ID_COLUMNS | grepl("(_by|user_id|email|external_id|student_id)$", name, ignore.case = TRUE)
columns_of <- function(table) dbGetQuery(con, sprintf("PRAGMA table_info(%s);", dbQuoteIdentifier(con, table)))
q <- function(x) as.character(dbQuoteIdentifier(con, x))
clean <- function(x) { x <- trimws(as.character(x)); x[!is.na(x) & nzchar(x)] }

# 2. Everyone who appears anywhere, and what will be searched for at the end.
users <- data.frame(user_id = character(0), display_name = character(0), is_admin = integer(0))
if ("users" %in% tables) users <- dbGetQuery(con, "SELECT user_id, display_name, COALESCE(is_admin,0) AS is_admin FROM users;")
seen_ids <- character(0); seen_names <- character(0)
for (table in tables) {
  cols <- columns_of(table)$name
  for (col in cols[is_id_column(cols)])
    seen_ids <- c(seen_ids, clean(dbGetQuery(con, sprintf("SELECT DISTINCT %s AS v FROM %s;", q(col), q(table)))$v))
  for (col in intersect(cols, NAME_COLUMNS))
    seen_names <- c(seen_names, clean(dbGetQuery(con, sprintf("SELECT DISTINCT %s AS v FROM %s;", q(col), q(table)))$v))
}
all_ids <- unique(tolower(seen_ids))
admin_ids <- tolower(clean(users$user_id[users$is_admin == 1L]))
# Numbered in random order, so a number says nothing about the roster.
all_ids <- sample(all_ids)
is_admin <- all_ids %in% admin_ids
masked_id <- character(length(all_ids)); masked_name <- character(length(all_ids))
masked_id[!is_admin] <- sprintf("student%04d@masked.invalid", seq_len(sum(!is_admin)))
masked_name[!is_admin] <- sprintf("Student %04d", seq_len(sum(!is_admin)))
masked_id[is_admin] <- sprintf("instructor%02d@masked.invalid", seq_len(sum(is_admin)))
masked_name[is_admin] <- sprintf("Instructor %02d", seq_len(sum(is_admin)))
original_names <- unique(seen_names)

dbExecute(con, "CREATE TEMP TABLE mask_map(original TEXT PRIMARY KEY, masked_id TEXT, masked_name TEXT);")
if (length(all_ids)) dbExecute(con, "INSERT INTO mask_map VALUES(?,?,?);", params = list(all_ids, masked_id, masked_name))

# 3. Replace, blank and remove. One transaction: all of it or none.
dbWithTransaction(con, {
  # Rows whose key is a person can collide once two spellings of one ID map to
  # the same made-up ID; OR REPLACE keeps one of them.
  for (table in tables) {
    cols <- columns_of(table)$name
    # Names first, while the row's real user ID can still be looked up.
    for (col in intersect(cols, NAME_COLUMNS)) {
      if ("user_id" %in% cols)
        dbExecute(con, sprintf(
          "UPDATE %s SET %s=COALESCE((SELECT masked_name FROM mask_map WHERE original=LOWER(TRIM(%s.user_id))), 'Masked name')
           WHERE %s IS NOT NULL AND TRIM(%s)<>'';", q(table), q(col), q(table), q(col), q(col)))
      else dbExecute(con, sprintf("UPDATE %s SET %s='Masked name' WHERE %s IS NOT NULL AND TRIM(%s)<>'';", q(table), q(col), q(col), q(col)))
    }
    for (col in cols[is_id_column(cols)])
      dbExecute(con, sprintf(
        "UPDATE OR REPLACE %s SET %s=(SELECT masked_id FROM mask_map WHERE original=LOWER(TRIM(%s.%s)))
         WHERE %s IS NOT NULL AND TRIM(%s)<>'';", q(table), q(col), q(table), q(col), q(col), q(col)))
    for (col in intersect(cols, FREE_TEXT_COLUMNS))
      dbExecute(con, sprintf("UPDATE %s SET %s='' WHERE %s IS NOT NULL AND %s<>'';", q(table), q(col), q(col), q(col)))
  }
  # Team names, the same replacement in every table that names a team.
  teams <- character(0)
  for (table in tables) for (col in intersect(columns_of(table)$name, TEAM_COLUMNS))
    teams <- c(teams, clean(dbGetQuery(con, sprintf("SELECT DISTINCT %s AS v FROM %s;", q(col), q(table)))$v))
  teams <- sample(unique(teams))
  # Two passes. A real team may already be called "Team 2"; renaming another
  # team to that directly would collide with it where team names must be
  # unique. So every team first gets a placeholder no real team can have.
  placeholder <- paste0("masked-team-placeholder-", seq_along(teams))
  for (table in tables) for (col in intersect(columns_of(table)$name, TEAM_COLUMNS)) {
    for (i in seq_along(teams))
      dbExecute(con, sprintf("UPDATE %s SET %s=? WHERE %s=?;", q(table), q(col), q(col)), params = list(placeholder[i], teams[i]))
    for (i in seq_along(teams))
      dbExecute(con, sprintf("UPDATE %s SET %s=? WHERE %s=?;", q(table), q(col), q(col)), params = list(paste("Team", i), placeholder[i]))
  }
  # Passwords, sign-in sessions, exam question text.
  if ("users" %in% tables && "pw_hash" %in% columns_of("users")$name) dbExecute(con, "UPDATE users SET pw_hash='';")
  if ("arcade_sessions" %in% tables) dbExecute(con, "DELETE FROM arcade_sessions;")
  if ("flex_questions" %in% tables) {
    dbExecute(con, "UPDATE flex_questions SET question_text='Question ' || id;")
    # Exhibits, model answers and rubrics are exam content too.
    for (col in intersect(c("exhibit_json", "model_answer", "rubric_json"), columns_of("flex_questions")$name))
      dbExecute(con, sprintf("UPDATE flex_questions SET %s=NULL;", q(col)))
  }
  # Stored secrets and announcements, in every key/value table.
  for (table in tables) {
    cols <- columns_of(table)$name
    if (!all(c("key", "value") %in% cols)) next
    keys <- dbGetQuery(con, sprintf("SELECT key FROM %s;", q(table)))$key
    for (key in keys[grepl(SECRET_KEY_PATTERN, keys, ignore.case = TRUE)]) dbExecute(con, sprintf("DELETE FROM %s WHERE key=?;", q(table)), params = list(key))
    for (key in keys[grepl(ANNOUNCEMENT_KEY_PATTERN, keys, ignore.case = TRUE)]) dbExecute(con, sprintf("UPDATE %s SET value='' WHERE key=?;", q(table)), params = list(key))
  }
})
# 4. Whatever is left. Any text cell, in any column of any table, that still
# holds an original ID, a name or an e-mail address has that part replaced.
# This catches IDs and names in columns nobody listed: an ID used as a creator,
# a name typed into a title. Matches are whole words only, so a student called
# "Art" does not blank the word "particle".
needles <- unique(tolower(c(all_ids, original_names)))
needles <- needles[nchar(needles) >= 3L]
needles <- setdiff(needles, c("admin", "instructor", "student", "system", "demo", "prof", "fixture", "test", "user"))
quote_regex <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
person_pattern <- if (length(needles))
  paste0("(?<![a-z0-9])(", paste(quote_regex(needles[order(-nchar(needles))]), collapse = "|"), ")(?![a-z0-9])") else NA_character_
email_pattern <- "[A-Za-z0-9._%+-]+@(?!masked\\.invalid)[A-Za-z0-9.-]+\\.[A-Za-z]{2,}"
identifying <- function(cells) {
  hit <- grepl(email_pattern, cells, perl = TRUE)
  if (!is.na(person_pattern)) hit <- hit | grepl(person_pattern, cells, perl = TRUE, ignore.case = TRUE)
  hit
}
text_columns <- function(table) {
  info <- columns_of(table)
  info$name[toupper(info$type) %in% c("TEXT", "", "BLOB", "CLOB") | grepl("CHAR", toupper(info$type))]
}
redacted <- data.frame(table = character(0), column = character(0), cells = integer(0), stringsAsFactors = FALSE)
dbWithTransaction(con, {
  for (table in tables) for (col in text_columns(table)) {
    cells <- clean(dbGetQuery(con, sprintf("SELECT DISTINCT CAST(%s AS TEXT) AS v FROM %s;", q(col), q(table)))$v)
    cells <- cells[identifying(cells)]
    if (!length(cells)) next
    fixed <- gsub(email_pattern, "masked@masked.invalid", cells, perl = TRUE)
    if (!is.na(person_pattern)) fixed <- gsub(person_pattern, "[masked]", fixed, perl = TRUE, ignore.case = TRUE)
    for (i in seq_along(cells))
      dbExecute(con, sprintf("UPDATE OR REPLACE %s SET %s=? WHERE CAST(%s AS TEXT)=?;", q(table), q(col), q(col)), params = list(fixed[i], cells[i]))
    redacted <- rbind(redacted, data.frame(table = table, column = col, cells = length(cells), stringsAsFactors = FALSE))
  }
})
# Rewrite the file so nothing removed above survives in unused pages.
dbExecute(con, "VACUUM;")

# 5. Search the whole copy once more. Nothing should be left.
leaks <- data.frame(table = character(0), column = character(0), cells = integer(0), stringsAsFactors = FALSE)
for (table in tables) for (col in text_columns(table)) {
  cells <- clean(dbGetQuery(con, sprintf("SELECT DISTINCT CAST(%s AS TEXT) AS v FROM %s;", q(col), q(table)))$v)
  bad <- sum(identifying(cells))
  if (bad > 0L) leaks <- rbind(leaks, data.frame(table = table, column = col, cells = bad, stringsAsFactors = FALSE))
}
if (nrow(leaks)) {
  message("Not finished: the copy still contained identifying text in these places (values are not shown):")
  print(leaks, row.names = FALSE)
  stop("Identifying text survived both passes. Send this list back; the script needs a fix.", call. = FALSE)
}
if (nrow(redacted)) {
  message("Identifying text found outside the listed columns was replaced with [masked] in:")
  print(redacted, row.names = FALSE)
}

rows <- sum(vapply(tables, function(table) dbGetQuery(con, sprintf("SELECT COUNT(*) n FROM %s;", q(table)))$n, numeric(1)))
summary_line <- (sprintf("Masked copy written to %s\n  %d tables, %d rows, %d people (%d instructors), %d teams.\n  Checked every text cell for %d original IDs and names and for e-mail addresses: none found.\n",
            masked_path, length(tables), as.integer(rows), length(all_ids), sum(is_admin),
            length(unique(unlist(lapply(tables, function(table) if ("policy_team" %in% columns_of(table)$name)
              dbGetQuery(con, sprintf("SELECT DISTINCT policy_team v FROM %s;", q(table)))$v)))), length(needles)))
summary_line
}

result <- tryCatch(mask_database(), error = function(e) e)
if (inherits(result, "error")) {
  unlink(c(work_path, paste0(work_path, "-journal"), paste0(work_path, "-wal"), paste0(work_path, "-shm")))
  message("Stopped: ", conditionMessage(result), "\nNo masked file was written.")
  quit(save = "no", status = 1)
}
if (!file.rename(work_path, masked_path)) { unlink(work_path); stop("Could not give the finished copy its name: ", masked_path, call. = FALSE) }
cat(result)
