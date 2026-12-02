# No-stakes classroom Voting Lab. This module owns only voting_* tables.
VOTING_LAB_NOTICE <- paste(
  "This is a no-stakes classroom game. Your choices do not affect jobs,",
  "tokens, participation credit, or grades."
)

voting_lab_init <- function(con) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS voting_games(
    game_id INTEGER PRIMARY KEY AUTOINCREMENT,
    scope_key TEXT NOT NULL,
    course TEXT NOT NULL DEFAULT '',
    sections TEXT NOT NULL DEFAULT '',
    title TEXT NOT NULL,
    status TEXT NOT NULL DEFAULT 'draft',
    created_by TEXT NOT NULL,
    created_at TEXT DEFAULT CURRENT_TIMESTAMP,
    updated_at TEXT DEFAULT CURRENT_TIMESTAMP,
    archived_at TEXT
  )")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_voting_games_scope_status
    ON voting_games(scope_key,status,game_id)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS voting_options(
    option_id INTEGER PRIMARY KEY AUTOINCREMENT,
    game_id INTEGER NOT NULL,
    label TEXT NOT NULL,
    display_order INTEGER NOT NULL,
    UNIQUE(game_id,display_order),
    FOREIGN KEY(game_id) REFERENCES voting_games(game_id)
  )")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS voting_role_labels(
    game_id INTEGER NOT NULL,
    voter_type TEXT NOT NULL CHECK(voter_type IN ('A','B','C')),
    label TEXT NOT NULL,
    updated_at TEXT DEFAULT CURRENT_TIMESTAMP,
    PRIMARY KEY(game_id,voter_type),
    FOREIGN KEY(game_id) REFERENCES voting_games(game_id)
  )")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS voting_roles(
    game_id INTEGER NOT NULL,
    student_id TEXT NOT NULL,
    voter_type TEXT NOT NULL CHECK(voter_type IN ('A','B','C')),
    preference_json TEXT NOT NULL,
    assigned_at TEXT DEFAULT CURRENT_TIMESTAMP,
    PRIMARY KEY(game_id,student_id),
    FOREIGN KEY(game_id) REFERENCES voting_games(game_id)
  )")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS voting_rounds(
    round_id INTEGER PRIMARY KEY AUTOINCREMENT,
    game_id INTEGER NOT NULL,
    method TEXT NOT NULL CHECK(method IN ('pairwise','sequential_agenda','plurality','irv','approval','negative')),
    title TEXT NOT NULL,
    agenda_json TEXT,
    status TEXT NOT NULL DEFAULT 'open' CHECK(status IN ('open','closed','revealed')),
    strategic INTEGER NOT NULL DEFAULT 0,
    source_round_id INTEGER,
    opened_at TEXT DEFAULT CURRENT_TIMESTAMP,
    closed_at TEXT,
    results_released_at TEXT,
    updated_at TEXT DEFAULT CURRENT_TIMESTAMP,
    FOREIGN KEY(game_id) REFERENCES voting_games(game_id)
  )")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_voting_rounds_game_status
    ON voting_rounds(game_id,status,round_id)")
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS voting_ballots(
    round_id INTEGER NOT NULL,
    student_id TEXT NOT NULL,
    ballot_json TEXT NOT NULL,
    submitted_at TEXT DEFAULT CURRENT_TIMESTAMP,
    updated_at TEXT DEFAULT CURRENT_TIMESTAMP,
    PRIMARY KEY(round_id,student_id),
    FOREIGN KEY(round_id) REFERENCES voting_rounds(round_id)
  )")
  invisible(TRUE)
}

voting_balanced_counts <- function(n) {
  n <- max(0L, as.integer(n))
  base <- n %/% 3L
  extra <- n %% 3L
  setNames(base + as.integer(seq_len(3L) <= extra), c("A", "B", "C"))
}

voting_default_role_shares <- function() setNames(c(34, 33, 33), c("A", "B", "C"))

voting_shares_to_counts <- function(shares, n) {
  types <- c("A", "B", "C")
  if (is.null(names(shares))) names(shares) <- types[seq_along(shares)]
  shares <- suppressWarnings(as.numeric(shares[types])); names(shares) <- types
  if (anyNA(shares) || any(!is.finite(shares)) || any(shares < 0))
    stop("Group shares must be nonnegative numbers.")
  if (abs(sum(shares) - 100) > 1e-7)
    stop("Group shares must add to 100%.")
  n <- max(0L, as.integer(n))
  exact <- n * shares / 100
  counts <- floor(exact)
  remaining <- n - sum(counts)
  if (remaining > 0L) {
    recipients <- order(-(exact - counts), seq_along(types))[seq_len(remaining)]
    counts[recipients] <- counts[recipients] + 1L
  }
  setNames(as.integer(counts), types)
}

voting_validate_counts <- function(counts, n) {
  counts <- suppressWarnings(as.integer(counts[c("A", "B", "C")]))
  names(counts) <- c("A", "B", "C")
  if (anyNA(counts) || any(counts < 0L) || sum(counts) != as.integer(n))
    stop("Type counts must be nonnegative and add to the eligible voter count.")
  counts
}

voting_majority_warning <- function(counts) {
  total <- sum(counts)
  total > 0L && any(counts * 2L >= total)
}

voting_default_role_labels <- function() setNames(paste("Type", c("A", "B", "C")), c("A", "B", "C"))

voting_validate_role_labels <- function(labels) {
  types <- c("A", "B", "C")
  if (is.null(names(labels))) names(labels) <- types[seq_along(labels)]
  labels <- trimws(as.character(labels[types])); names(labels) <- types
  if (anyNA(labels) || any(!nzchar(labels))) stop("Enter a name for each voter group.")
  if (anyDuplicated(tolower(labels))) stop("Give each voter group a different name.")
  labels
}

voting_get_role_labels <- function(con, game_id) {
  labels <- voting_default_role_labels()
  rows <- DBI::dbGetQuery(con,
    "SELECT voter_type,label FROM voting_role_labels WHERE game_id=? ORDER BY voter_type",
    params=list(as.integer(game_id)))
  if (nrow(rows)) labels[rows$voter_type] <- rows$label
  voting_validate_role_labels(labels)
}

voting_role_preferences <- function(option_ids) {
  stopifnot(length(option_ids) == 3L)
  list(
    A = as.integer(option_ids[c(1, 2, 3)]),
    B = as.integer(option_ids[c(2, 3, 1)]),
    C = as.integer(option_ids[c(3, 1, 2)])
  )
}

voting_assign_roles <- function(con, game_id, student_ids, counts, seed = NULL, role_labels = NULL) {
  student_ids <- unique(as.character(student_ids))
  student_ids <- student_ids[nzchar(student_ids)]
  counts <- voting_validate_counts(counts, length(student_ids))
  role_labels <- if (is.null(role_labels)) voting_get_role_labels(con, game_id) else voting_validate_role_labels(role_labels)
  options <- DBI::dbGetQuery(con,
    "SELECT option_id FROM voting_options WHERE game_id=? ORDER BY display_order",
    params = list(as.integer(game_id)))$option_id
  if (length(options) != 3L) stop("A Voting Lab game must have exactly three proposals.")
  if (!is.null(seed)) set.seed(seed)
  assigned_types <- sample(rep(names(counts), counts), length(student_ids), replace = FALSE)
  prefs <- voting_role_preferences(options)
  DBI::dbWithTransaction(con, {
    for (type in names(role_labels)) DBI::dbExecute(con,
      "INSERT INTO voting_role_labels(game_id,voter_type,label) VALUES(?,?,?)
       ON CONFLICT(game_id,voter_type) DO UPDATE SET label=excluded.label,updated_at=CURRENT_TIMESTAMP",
      params=list(as.integer(game_id), type, role_labels[[type]]))
    DBI::dbExecute(con, "DELETE FROM voting_roles WHERE game_id=?", params=list(as.integer(game_id)))
    for (i in seq_along(student_ids)) {
      type <- assigned_types[i]
      DBI::dbExecute(con,
        "INSERT INTO voting_roles(game_id,student_id,voter_type,preference_json) VALUES(?,?,?,?)",
        params=list(as.integer(game_id), student_ids[i], type,
                    jsonlite::toJSON(unname(prefs[[type]]), auto_unbox=TRUE)))
    }
    DBI::dbExecute(con,
      "UPDATE voting_games SET status='roles_assigned',updated_at=CURRENT_TIMESTAMP WHERE game_id=? AND status='draft'",
      params=list(as.integer(game_id)))
  })
  invisible(table(factor(assigned_types, levels=c("A","B","C"))))
}

voting_create_game <- function(con, scope_key, course, sections, title, created_by,
                               labels=c("Transit","Housing","Highway")) {
  labels <- trimws(as.character(labels))
  if (length(labels) != 3L || any(!nzchar(labels)) || anyDuplicated(tolower(labels)))
    stop("Enter three different, nonblank proposal names.")
  id <- DBI::dbWithTransaction(con, {
    DBI::dbExecute(con,
      "INSERT INTO voting_games(scope_key,course,sections,title,status,created_by) VALUES(?,?,?,?, 'draft', ?)",
      params=list(scope_key, course, paste(sections,collapse="||"), title, created_by))
    game_id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id[1]
    for (i in seq_along(labels)) DBI::dbExecute(con,
      "INSERT INTO voting_options(game_id,label,display_order) VALUES(?,?,?)",
      params=list(game_id, labels[i], i))
    for (type in c("A","B","C")) DBI::dbExecute(con,
      "INSERT INTO voting_role_labels(game_id,voter_type,label) VALUES(?,?,?)",
      params=list(game_id, type, paste("Type", type)))
    game_id
  })
  as.integer(id)
}

voting_save_options <- function(con, game_id, labels) {
  labels <- trimws(as.character(labels))
  if (length(labels) != 3L || any(!nzchar(labels)) || anyDuplicated(tolower(labels)))
    stop("Enter three different, nonblank proposal names.")
  game <- DBI::dbGetQuery(con, "SELECT status FROM voting_games WHERE game_id=?", params=list(game_id))
  if (nrow(game) != 1L || game$status[1] != "draft") stop("Proposal names lock when roles are published.")
  DBI::dbWithTransaction(con, {
    for (i in seq_along(labels)) DBI::dbExecute(con,
      "UPDATE voting_options SET label=? WHERE game_id=? AND display_order=?",
      params=list(labels[i], as.integer(game_id), i))
    DBI::dbExecute(con, "UPDATE voting_games SET updated_at=CURRENT_TIMESTAMP WHERE game_id=?", params=list(game_id))
  })
  invisible(TRUE)
}

voting_open_round <- function(con, game_id, method, title, agenda=list(), strategic=FALSE,
                              source_round_id=NA_integer_) {
  methods <- c("pairwise","sequential_agenda","plurality","irv","approval","negative")
  if (!method %in% methods) stop("Choose a supported voting method.")
  game <- DBI::dbGetQuery(con, "SELECT status FROM voting_games WHERE game_id=?", params=list(game_id))
  if (nrow(game) != 1L || game$status[1] %in% c("draft","archived")) stop("Publish roles before opening a round.")
  open_n <- DBI::dbGetQuery(con,
    "SELECT COUNT(*) n FROM voting_rounds WHERE game_id=? AND status='open'", params=list(game_id))$n[1]
  if (open_n > 0L) stop("Close the current round before opening another.")
  if (isTRUE(strategic)) {
    source <- DBI::dbGetQuery(con,
      "SELECT method,status FROM voting_rounds WHERE round_id=? AND game_id=?",
      params=list(as.integer(source_round_id), as.integer(game_id)))
    if (nrow(source) != 1L || source$status[1] != "revealed" || source$method[1] != method)
      stop("A strategic replay needs a revealed source round using the same method.")
  } else source_round_id <- NA_integer_
  agenda_json <- jsonlite::toJSON(agenda, auto_unbox=TRUE, null="null")
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con,
      "INSERT INTO voting_rounds(game_id,method,title,agenda_json,status,strategic,source_round_id) VALUES(?,?,?,?, 'open', ?, ?)",
      params=list(as.integer(game_id), method, title, agenda_json, as.integer(strategic), source_round_id))
    id <- DBI::dbGetQuery(con, "SELECT last_insert_rowid() id")$id[1]
    DBI::dbExecute(con, "UPDATE voting_games SET status='round_open',updated_at=CURRENT_TIMESTAMP WHERE game_id=?", params=list(game_id))
    id
  })
}

voting_validate_ballot <- function(method, ballot, option_ids, agenda=list()) {
  option_ids <- as.integer(option_ids)
  if (method == "pairwise") {
    pair <- as.integer(unlist(agenda$pair %||% integer(0)))
    choice <- suppressWarnings(as.integer(ballot$choice %||% NA))
    if (length(pair) != 2L || !choice %in% pair) stop("Choose one proposal in this comparison.")
    return(list(choice=choice))
  }
  if (method == "plurality") {
    choice <- suppressWarnings(as.integer(ballot$choice %||% NA))
    if (!choice %in% option_ids) stop("Choose one proposal.")
    return(list(choice=choice))
  }
  if (method %in% c("irv","sequential_agenda")) {
    ranking <- suppressWarnings(as.integer(unlist(ballot$ranking %||% integer(0))))
    if (length(ranking) != length(option_ids) || anyDuplicated(ranking) || !setequal(ranking,option_ids))
      stop("Rank every proposal exactly once.")
    return(list(ranking=ranking))
  }
  if (method == "approval") {
    approved <- unique(suppressWarnings(as.integer(unlist(ballot$approved %||% integer(0)))))
    if (!length(approved) || any(!approved %in% option_ids)) stop("Approve one or more proposals.")
    return(list(approved=approved))
  }
  if (method == "negative") {
    against <- suppressWarnings(as.integer(ballot$against %||% NA))
    if (!against %in% option_ids) stop("Choose one proposal to vote against.")
    return(list(against=against))
  }
  stop("Unsupported voting method.")
}

voting_submit_ballot <- function(con, round_id, student_id, ballot) {
  round <- DBI::dbGetQuery(con,
    "SELECT r.method,r.agenda_json,r.status,r.game_id FROM voting_rounds r
     JOIN voting_roles vr ON vr.game_id=r.game_id AND LOWER(vr.student_id)=LOWER(?)
     WHERE r.round_id=?",
    params=list(student_id, as.integer(round_id)))
  if (nrow(round) != 1L || round$status[1] != "open") stop("This round is closed or you are not an assigned voter.")
  options <- DBI::dbGetQuery(con,
    "SELECT option_id FROM voting_options WHERE game_id=? ORDER BY display_order",
    params=list(round$game_id[1]))$option_id
  agenda <- tryCatch(jsonlite::fromJSON(round$agenda_json[1], simplifyVector=FALSE), error=function(e)list())
  clean <- voting_validate_ballot(round$method[1], ballot, options, agenda)
  payload <- jsonlite::toJSON(clean, auto_unbox=TRUE)
  n <- DBI::dbExecute(con,
    "INSERT INTO voting_ballots(round_id,student_id,ballot_json)
     SELECT ?,?,? WHERE EXISTS(SELECT 1 FROM voting_rounds WHERE round_id=? AND status='open')
     ON CONFLICT(round_id,student_id) DO UPDATE SET ballot_json=excluded.ballot_json,updated_at=CURRENT_TIMESTAMP",
    params=list(as.integer(round_id), student_id, payload, as.integer(round_id)))
  if (n != 1L) stop("This round has closed; your ballot was not saved.")
  invisible(TRUE)
}

voting_close_round <- function(con, round_id) {
  round <- DBI::dbGetQuery(con, "SELECT game_id,status FROM voting_rounds WHERE round_id=?", params=list(round_id))
  if (nrow(round) != 1L || round$status[1] != "open") stop("Only an open round can be closed.")
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "UPDATE voting_rounds SET status='closed',closed_at=CURRENT_TIMESTAMP,updated_at=CURRENT_TIMESTAMP WHERE round_id=? AND status='open'", params=list(round_id))
    DBI::dbExecute(con, "UPDATE voting_games SET status='round_closed',updated_at=CURRENT_TIMESTAMP WHERE game_id=?", params=list(round$game_id[1]))
  })
  invisible(TRUE)
}

voting_reopen_round <- function(con, round_id) {
  round <- DBI::dbGetQuery(con, "SELECT game_id,status FROM voting_rounds WHERE round_id=?", params=list(round_id))
  if (nrow(round) != 1L || round$status[1] != "closed") stop("Only a closed, unrevealed round can be reopened.")
  open_n <- DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM voting_rounds WHERE game_id=? AND status='open'", params=list(round$game_id[1]))$n[1]
  if (open_n) stop("Another round is already open.")
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "UPDATE voting_rounds SET status='open',closed_at=NULL,updated_at=CURRENT_TIMESTAMP WHERE round_id=?", params=list(round_id))
    DBI::dbExecute(con, "UPDATE voting_games SET status='round_open',updated_at=CURRENT_TIMESTAMP WHERE game_id=?", params=list(round$game_id[1]))
  })
  invisible(TRUE)
}

voting_reveal_round <- function(con, round_id) {
  round <- DBI::dbGetQuery(con, "SELECT game_id,status FROM voting_rounds WHERE round_id=?", params=list(round_id))
  if (nrow(round) != 1L || round$status[1] != "closed") stop("Close the round before revealing results.")
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "UPDATE voting_rounds SET status='revealed',results_released_at=CURRENT_TIMESTAMP,updated_at=CURRENT_TIMESTAMP WHERE round_id=?", params=list(round_id))
    DBI::dbExecute(con, "UPDATE voting_games SET status='results_revealed',updated_at=CURRENT_TIMESTAMP WHERE game_id=?", params=list(round$game_id[1]))
  })
  invisible(TRUE)
}

voting_ballot_rows <- function(con, round_id) {
  rows <- DBI::dbGetQuery(con,
    "SELECT b.student_id,b.ballot_json,vr.voter_type FROM voting_ballots b
     JOIN voting_rounds r ON r.round_id=b.round_id
     JOIN voting_roles vr ON vr.game_id=r.game_id AND LOWER(vr.student_id)=LOWER(b.student_id)
     WHERE b.round_id=? ORDER BY b.student_id", params=list(as.integer(round_id)))
  rows$ballot <- lapply(rows$ballot_json, function(x) jsonlite::fromJSON(x, simplifyVector=FALSE))
  rows
}

voting_winner <- function(totals, highest=TRUE) {
  if (!length(totals)) return(list(winner=integer(0), tie=TRUE))
  target <- if (highest) max(totals) else min(totals)
  winners <- as.integer(names(totals)[totals == target])
  list(winner=winners, tie=length(winners) != 1L)
}

voting_tabulate_pairwise <- function(ballots, pair) {
  pair <- as.integer(pair)
  choices <- vapply(ballots, function(b) as.integer(b$choice %||% NA), integer(1))
  totals <- setNames(vapply(pair, function(x) sum(choices == x, na.rm=TRUE), integer(1)), pair)
  win <- voting_winner(totals)
  list(totals=totals, winner=win$winner, tie=win$tie)
}

voting_tabulate_plurality <- function(ballots, option_ids) {
  choices <- vapply(ballots, function(b) as.integer(b$choice %||% NA), integer(1))
  totals <- setNames(vapply(option_ids, function(x) sum(choices == x,na.rm=TRUE),integer(1)),option_ids)
  win <- voting_winner(totals)
  list(totals=totals,winner=win$winner,tie=win$tie)
}

voting_rank_prefers <- function(ballot, left, right) {
  ranking <- as.integer(unlist(ballot$ranking %||% integer(0)))
  match(left,ranking) < match(right,ranking)
}

voting_tabulate_sequential <- function(ballots, first_pair, remaining) {
  pair <- as.integer(first_pair); remaining <- as.integer(remaining)[1]
  first_totals <- setNames(vapply(pair, function(x) sum(vapply(ballots, function(b) voting_rank_prefers(b,x,setdiff(pair,x)),logical(1)),na.rm=TRUE),integer(1)),pair)
  first <- voting_winner(first_totals)
  if (first$tie) return(list(first_totals=first_totals,first_winner=first$winner,final_totals=numeric(0),winner=first$winner,tie=TRUE,agenda_tie=TRUE))
  finalist <- first$winner[1]
  final_pair <- c(finalist,remaining)
  final_totals <- setNames(vapply(final_pair, function(x) sum(vapply(ballots,function(b)voting_rank_prefers(b,x,setdiff(final_pair,x)),logical(1)),na.rm=TRUE),integer(1)),final_pair)
  final <- voting_winner(final_totals)
  list(first_totals=first_totals,first_winner=first$winner,final_totals=final_totals,winner=final$winner,tie=final$tie,agenda_tie=FALSE)
}

voting_tabulate_irv <- function(ballots, option_ids) {
  rankings <- lapply(ballots, function(b) as.integer(unlist(b$ranking)))
  first <- setNames(vapply(option_ids,function(x)sum(vapply(rankings,function(r)r[1]==x,logical(1)),na.rm=TRUE),integer(1)),option_ids)
  majority <- names(first)[first > length(rankings)/2]
  if (length(majority)) return(list(first_totals=first,eliminated=integer(0),transfers=setNames(integer(0),character(0)),final_totals=first,winner=as.integer(majority[1]),tie=FALSE))
  low <- as.integer(names(first)[first == min(first)])
  if (length(low) != 1L) return(list(first_totals=first,eliminated=low,transfers=setNames(integer(0),character(0)),final_totals=first,winner=low,tie=TRUE,elimination_tie=TRUE))
  remaining <- setdiff(option_ids,low)
  transfers <- setNames(vapply(remaining,function(x)sum(vapply(rankings,function(r)r[1]==low && r[match(TRUE,r %in% remaining)]==x,logical(1)),na.rm=TRUE),integer(1)),remaining)
  final <- first[as.character(remaining)] + transfers
  win <- voting_winner(final)
  list(first_totals=first,eliminated=low,transfers=transfers,final_totals=final,winner=win$winner,tie=win$tie,elimination_tie=FALSE)
}

voting_tabulate_approval <- function(ballots, option_ids) {
  totals <- setNames(vapply(option_ids,function(x)sum(vapply(ballots,function(b)x %in% as.integer(unlist(b$approved)),logical(1)),na.rm=TRUE),integer(1)),option_ids)
  win <- voting_winner(totals)
  list(totals=totals,winner=win$winner,tie=win$tie)
}

voting_tabulate_negative <- function(ballots, option_ids) {
  against <- vapply(ballots,function(b)as.integer(b$against %||% NA),integer(1))
  totals <- setNames(vapply(option_ids,function(x)sum(against==x,na.rm=TRUE),integer(1)),option_ids)
  win <- voting_winner(totals, highest=FALSE)
  list(totals=totals,winner=win$winner,tie=win$tie)
}

voting_tabulate <- function(method, ballots, option_ids, agenda=list()) {
  switch(method,
    pairwise=voting_tabulate_pairwise(ballots,as.integer(unlist(agenda$pair))),
    sequential_agenda=voting_tabulate_sequential(ballots,as.integer(unlist(agenda$first_pair)),as.integer(agenda$remaining)),
    plurality=voting_tabulate_plurality(ballots,option_ids),
    irv=voting_tabulate_irv(ballots,option_ids),
    approval=voting_tabulate_approval(ballots,option_ids),
    negative=voting_tabulate_negative(ballots,option_ids),
    stop("Unsupported voting method."))
}

voting_round_result <- function(con, round_id, require_revealed=TRUE) {
  round <- DBI::dbGetQuery(con, "SELECT * FROM voting_rounds WHERE round_id=?", params=list(round_id))
  if (nrow(round) != 1L) stop("Round not found.")
  if (isTRUE(require_revealed) && round$status[1] != "revealed") stop("Results have not been released.")
  options <- DBI::dbGetQuery(con, "SELECT option_id,label,display_order FROM voting_options WHERE game_id=? ORDER BY display_order", params=list(round$game_id[1]))
  ballots <- voting_ballot_rows(con,round_id)$ballot
  agenda <- tryCatch(jsonlite::fromJSON(round$agenda_json[1],simplifyVector=FALSE),error=function(e)list())
  result <- voting_tabulate(round$method[1],ballots,options$option_id,agenda)
  list(round=round[1,],options=options,result=result,n=length(ballots))
}

voting_cycle <- function(pairwise_results, option_ids) {
  option_ids <- as.integer(option_ids)
  edges <- lapply(pairwise_results,function(x)if(!isTRUE(x$result$tie)&&length(x$result$winner)==1L)c(as.integer(x$result$winner),setdiff(as.integer(unlist(x$agenda$pair)),as.integer(x$result$winner))) else integer(0))
  edges <- Filter(function(x)length(x)==2L,edges)
  if (length(edges)<3L) return(list(found=FALSE,path=integer(0)))
  for (start in option_ids) for (mid in setdiff(option_ids,start)) {
    last <- setdiff(option_ids,c(start,mid))
    has <- function(a,b) any(vapply(edges,function(e)identical(as.integer(e),c(a,b)),logical(1)))
    if (has(start,mid)&&has(mid,last)&&has(last,start)) return(list(found=TRUE,path=c(start,mid,last,start)))
  }
  list(found=FALSE,path=integer(0))
}

voting_strategic_comparison <- function(con, round_id) {
  round <- DBI::dbGetQuery(con, "SELECT source_round_id,game_id,status FROM voting_rounds WHERE round_id=? AND strategic=1", params=list(round_id))
  if (nrow(round)!=1L || round$status[1]!="revealed" || is.na(round$source_round_id[1])) stop("Strategic comparison is not available.")
  src <- voting_ballot_rows(con,round$source_round_id[1]); replay <- voting_ballot_rows(con,round_id)
  joined <- merge(src[,c("student_id","ballot_json","voter_type")],replay[,c("student_id","ballot_json")],by="student_id",suffixes=c("_source","_replay"))
  joined$changed <- joined$ballot_json_source != joined$ballot_json_replay
  by_type <- aggregate(changed~voter_type,joined,function(x)c(changed=sum(x),total=length(x)))
  list(changed=sum(joined$changed),total=nrow(joined),percent=if(nrow(joined))100*mean(joined$changed) else 0,by_type=by_type)
}

voting_method_label <- function(method) c(pairwise="Pairwise comparison",sequential_agenda="Sequential agenda",plurality="Plurality",irv="Ranked-choice voting",approval="Approval voting",negative="Negative voting")[[method]] %||% method

voting_result_ui <- function(bundle) {
  opt <- setNames(as.character(bundle$options$label),as.character(bundle$options$option_id))
  label_ids <- function(ids) paste(unname(opt[as.character(ids)]),collapse=" / ")
  totals_table <- function(totals,heading="Totals") {
    if (!length(totals)) return(NULL)
    shiny::tagList(shiny::tags$strong(heading),shiny::tags$table(class="table table-sm voting-results-table",shiny::tags$tbody(lapply(seq_along(totals),function(i)shiny::tags$tr(shiny::tags$td(opt[names(totals)[i]]),shiny::tags$td(as.integer(totals[i])))))))
  }
  r <- bundle$result
  winner <- if (isTRUE(r$tie)) paste("Tie:",label_ids(r$winner)) else paste("Winner:",label_ids(r$winner))
  shiny::div(class="voting-result-card",
    shiny::tags$h5(bundle$round$title),
    shiny::tags$p(class=if(isTRUE(r$tie))"voting-tie" else "voting-winner",shiny::tags$strong(winner)),
    switch(bundle$round$method,
      pairwise=totals_table(r$totals,"Pairwise totals"),
      sequential_agenda=shiny::tagList(totals_table(r$first_totals,"Stage 1"),totals_table(r$final_totals,"Stage 2")),
      plurality=totals_table(r$totals,"Votes"),
      irv=shiny::tagList(totals_table(r$first_totals,"First choices"),shiny::tags$p("Eliminated: ",label_ids(r$eliminated)),totals_table(r$transfers,"Transferred ballots"),totals_table(r$final_totals,"Final round")),
      approval=totals_table(r$totals,"Approvals"),
      negative=totals_table(r$totals,"Votes against")),
    shiny::tags$p(style="color:#777;font-size:.82rem;",sprintf("%d submitted ballot%s",bundle$n,if(bundle$n==1)"" else "s"))
  )
}
