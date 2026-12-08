# Server-side bridge from class-job-market extension purchases to the private
# Cloudflare assignment API. Never send ASSIGNMENT_ADMIN_TOKEN to browser code.
ASSIGNMENT_API_ORIGIN <- sub("/+$", "", Sys.getenv(
  "ASSIGNMENT_API_ORIGIN",
  "https://econ342-self-grading.kyle-g-coombs.workers.dev"))
ASSIGNMENT_ADMIN_TOKEN <- trimws(Sys.getenv("ASSIGNMENT_ADMIN_TOKEN", ""))

extension_sync_configured <- function() {
  nzchar(ASSIGNMENT_API_ORIGIN) && nzchar(ASSIGNMENT_ADMIN_TOKEN) &&
    requireNamespace("httr2", quietly = TRUE)
}

extension_sync_payload <- function(row) {
  list(
    source = "shiny-class-job-market",
    sourcePurchaseId = as.character(row$id[1]),
    assignmentId = as.character(row$cloudflare_assignment_id[1]),
    userId = as.character(row$user_id[1]),
    target = as.character(row$extension_target[1]),
    hours = as.numeric(row$hours[1]),
    purchasedAt = as.character(row$purchased_at[1])
  )
}

sync_extension_purchase <- function(purchase_id) {
  row <- db_query(
    "SELECT ep.id, ep.user_id, ep.hours, ep.purchased_at,
            COALESCE(ep.refund_status,'not_refunded') refund_status,
            ps.cloudflare_assignment_id, COALESCE(ps.extension_target,'submission') extension_target
     FROM extension_purchases ep
     JOIN problem_sets ps ON ps.id=ep.problem_set_id
     WHERE ep.id=?;",
    list(as.integer(purchase_id)))
  if (!nrow(row)) return(list(ok=FALSE, status="failed", error="Extension purchase not found"))
  if (identical(as.character(row$refund_status[1] %||% "not_refunded"), "refunded")) {
    db_exec("UPDATE extension_purchases SET sync_status='refunded',sync_error='Purchase was refunded locally' WHERE id=?;",
            list(as.integer(purchase_id)))
    return(list(ok=TRUE, status="refunded", error="Purchase was refunded locally"))
  }
  if (!nzchar(trimws(row$cloudflare_assignment_id[1] %||% ""))) {
    error <- "Assignment is not mapped to a Cloudflare assignment ID"
    db_exec("UPDATE extension_purchases SET sync_status='not_configured',sync_error=? WHERE id=?;",
            list(error, as.integer(purchase_id)))
    return(list(ok=FALSE, status="not_configured", error=error))
  }
  if (!extension_sync_configured()) {
    error <- "Set ASSIGNMENT_ADMIN_TOKEN in the Shiny server environment"
    db_exec("UPDATE extension_purchases SET sync_status='not_configured',sync_error=? WHERE id=?;",
            list(error, as.integer(purchase_id)))
    return(list(ok=FALSE, status="not_configured", error=error))
  }
  result <- tryCatch({
    response <- httr2::request(paste0(ASSIGNMENT_API_ORIGIN, "/api/admin/extensions/sync")) |>
      httr2::req_headers(Authorization=paste("Bearer", ASSIGNMENT_ADMIN_TOKEN)) |>
      httr2::req_body_json(extension_sync_payload(row), auto_unbox=TRUE) |>
      httr2::req_timeout(12) |>
      httr2::req_error(is_error=function(resp) FALSE) |>
      httr2::req_perform()
    body <- tryCatch(httr2::resp_body_json(response, simplifyVector=TRUE),
                     error=function(e) list())
    if (httr2::resp_status(response) >= 300)
      stop(body$error %||% paste("Cloudflare returned", httr2::resp_status(response)))
    list(ok=TRUE, status="synced", error="", response=body)
  }, error=function(e) list(ok=FALSE, status="failed", error=conditionMessage(e)))
  db_exec(
    "UPDATE extension_purchases SET sync_status=?,sync_error=?,synced_at=CASE WHEN ?='synced' THEN CURRENT_TIMESTAMP ELSE synced_at END WHERE id=?;",
    list(result$status, result$error, result$status, as.integer(purchase_id)))
  result
}


revoke_extension_purchase <- function(purchase_id) {
  row <- db_query(
    "SELECT ep.id, ep.user_id, ep.hours, ep.purchased_at,
            ps.cloudflare_assignment_id, COALESCE(ps.extension_target,'submission') extension_target
     FROM extension_purchases ep JOIN problem_sets ps ON ps.id=ep.problem_set_id
     WHERE ep.id=?;", list(as.integer(purchase_id)))
  if (!nrow(row)) return(list(ok=FALSE, status="failed", error="Extension purchase not found"))
  if (!extension_sync_configured())
    return(list(ok=FALSE, status="not_configured", error="Set ASSIGNMENT_ADMIN_TOKEN in the Shiny server environment"))
  if (!nzchar(trimws(row$cloudflare_assignment_id[1] %||% "")))
    return(list(ok=FALSE, status="not_configured", error="Assignment is not mapped to a Cloudflare assignment ID"))
  result <- tryCatch({
    response <- httr2::request(paste0(ASSIGNMENT_API_ORIGIN, "/api/admin/extensions/revoke")) |>
      httr2::req_headers(Authorization=paste("Bearer", ASSIGNMENT_ADMIN_TOKEN)) |>
      httr2::req_body_json(list(
        source="shiny-class-job-market",
        sourcePurchaseId=as.character(row$id[1]),
        assignmentId=as.character(row$cloudflare_assignment_id[1]),
        userId=as.character(row$user_id[1])), auto_unbox=TRUE) |>
      httr2::req_timeout(12) |>
      httr2::req_error(is_error=function(resp) FALSE) |>
      httr2::req_perform()
    body <- tryCatch(httr2::resp_body_json(response, simplifyVector=TRUE), error=function(e) list())
    if (httr2::resp_status(response) >= 300)
      stop(body$error %||% paste("Cloudflare returned", httr2::resp_status(response)))
    list(ok=TRUE, status="revoked", error="", response=body)
  }, error=function(e) list(ok=FALSE, status="failed", error=conditionMessage(e)))
  result
}


# Read-only server-side access to the Worker instructor review API. This uses
# the same ADMIN_TOKEN as extension syncing; no credential is exposed to clients.
assignment_review_configured <- function() {
  extension_sync_configured()
}

assignment_review_get <- function(path) {
  if (!assignment_review_configured())
    stop("Set ASSIGNMENT_ADMIN_TOKEN and install httr2")
  response <- httr2::request(paste0(ASSIGNMENT_API_ORIGIN, path)) |>
    httr2::req_headers(Authorization=paste("Bearer", ASSIGNMENT_ADMIN_TOKEN)) |>
    httr2::req_timeout(20) |>
    httr2::req_error(is_error=function(resp) FALSE) |>
    httr2::req_perform()
  body <- tryCatch(httr2::resp_body_json(response, simplifyVector=TRUE),
                   error=function(e) list())
  if (httr2::resp_status(response) >= 300) {
    detail <- body$error %||% body$message %||% "no response body"
    stop(sprintf("Cloudflare assignment API failed: HTTP %s at %s%s — %s", httr2::resp_status(response), ASSIGNMENT_API_ORIGIN, path, detail))
  }
  body
}

assignment_review_assignments <- function() {
  assignment_review_get("/api/admin/review/assignments")
}

assignment_review_gradebook_export <- function() {
  assignment_review_get("/api/admin/review/gradebook-export")
}

# The Shiny server supplies the authenticated scope for policy brief requests.
assignment_policy_brief <- function(scope, upload=NULL, upload_id=NULL, file=NULL, receipt=NULL) {
  path <- if (is.null(file)) "/api/admin/policy-briefs" else "/api/admin/policy-briefs/pdf"
  request <- httr2::request(paste0(ASSIGNMENT_API_ORIGIN, path)) |>
    httr2::req_headers(Authorization=paste("Bearer", ASSIGNMENT_ADMIN_TOKEN)) |>
    httr2::req_url_query(term=scope$term, course=scope$course, team=scope$team, receipt=receipt) |>
    httr2::req_options(followlocation=FALSE) |>
    httr2::req_timeout(25)
  if (!is.null(upload)) {
    request <- request |>
      httr2::req_headers(
        "X-Policy-Uploader"=utils::URLencode(scope$uploader, reserved=TRUE, repeated=TRUE),
        "X-Policy-Filename"=utils::URLencode(upload$name, reserved=TRUE, repeated=TRUE),
        "X-Policy-Upload-Id"=upload_id
      ) |>
      httr2::req_body_file(upload$datapath, type="application/pdf")
  }
  response <- httr2::req_perform(request, path=file)
  if (httr2::resp_status(response) != 200L) stop("Unexpected policy brief response")
  if (!is.null(file)) {
    if (!identical(httr2::resp_content_type(response), "application/pdf"))
      stop("Policy brief download is unavailable")
    return(invisible(NULL))
  }
  httr2::resp_body_json(response)$submission
}

worker_gradebook_pct <- function(row, policy) {
  pct <- suppressWarnings(as.numeric(row$gradePct[1] %||% NA_real_))
  # An instructor can set a final grade independently of student submission.
  if (identical(row$gradeSource[1], "instructor_override"))
    return(if (is.finite(pct)) pct else NA_real_)

  submitted <- identical(row$status[1], "submitted") &&
    nzchar(row$submittedAt[1] %||% "")
  if (identical(policy, "split_half")) {
    scan <- nzchar(row$scanVerifiedAt[1] %||% "")
    if (submitted && (scan || is.finite(pct))) return(100)
    if (scan) return(50)
    return(NA_real_)
  }
  if (submitted && is.finite(pct)) pct else NA_real_
}

worker_grade_schedules <- function(export) {
  summary <- export$assignmentSummary
  if (is.null(export$rows) || !is.data.frame(summary) || !nrow(summary)) return(data.frame())
  assignments <- assignment_review_assignments()
  if (!is.data.frame(assignments)) return(data.frame())
  assignments[assignments$id %in% summary$id, , drop = FALSE]
}

append_missing_worker_grades <- function(rows, assignments, offerings, enrolled, query,
                                         item_key, only_key = "", now = Sys.time()) {
  if (!is.data.frame(assignments) || !nrow(assignments) || !nrow(offerings)) return(rows)
  clean <- function(values) tolower(trimws(ifelse(is.na(values), "", as.character(values))))
  eligible <- grepl("^econ342-[0-9]{4}-ps[0-9]+$", assignments$id) &
    clean(assignments$courseId) %in% clean(offerings$offering_id)
  assignments <- assignments[eligible, , drop = FALSE]
  if (!nrow(assignments)) return(rows)

  if (nrow(rows)) {
    # For mapped offerings, use the local enrollment and extensions to determine all automatic zeros.
    supplied_zeros <- rows$gradeSource %in% "missing_initial_submission" &
      rows$assignmentId %in% assignments$id
    if (length(supplied_zeros)) rows <- rows[!supplied_zeros, , drop = FALSE]
  }

  synthetic <- lapply(seq_len(nrow(assignments)), function(i) {
    assignment <- assignments[i, , drop = FALSE]
    key <- item_key(list(gradebookKey = assignment$gradebookKey, assignmentTitle = assignment$title))
    if (nzchar(only_key) && !identical(only_key, key)) return(NULL)
    due <- as.POSIXct(assignment$dueAt, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
    if (is.na(due) || now < due) return(NULL)
    roster <- enrolled(clean(assignment$courseId))
    if (!nrow(roster)) return(NULL)
    user_ids <- clean(roster$user_id)
    display_names <- clean(roster$display_name)
    existing <- rows[rows$assignmentId %in% assignment$id, , drop = FALSE]

    submitted <- character(0)
    if (nrow(existing)) {
      for (nm in c("gradeSource", "scanVerifiedAt", "status", "completionOverride", "studentEmail", "externalId", "studentName"))
        if (is.null(existing[[nm]])) existing[[nm]] <- ""
      evidence <- existing[clean(existing$scanVerifiedAt) != "" |
        existing$status %in% "submitted" | existing$gradeSource %in% "instructor_override" |
        existing$completionOverride %in% c("pdf", "self_grading"), , drop = FALSE]
      for (j in seq_len(nrow(evidence))) {
        ids <- clean(c(evidence$studentEmail[j], evidence$externalId[j]))
        matches <- user_ids %in% ids[nzchar(ids)]
        # In uncertain matches, avoid assigning a zero where this may be a student's verified work.
        if (!any(matches) && nzchar(clean(evidence$studentName[j])))
          matches <- display_names == clean(evidence$studentName[j])
        submitted <- c(submitted, user_ids[matches])
      }
    }

    extensions <- query("SELECT LOWER(TRIM(ep.user_id)) user_id, SUM(ep.hours) hours
      FROM extension_purchases ep JOIN problem_sets ps ON ps.id=ep.problem_set_id
      WHERE ps.cloudflare_assignment_id=? AND COALESCE(ps.extension_target,'submission')='submission'
        AND COALESCE(ep.approval_status,'approved')='approved'
        AND COALESCE(ep.refund_status,'not_refunded')<>'refunded'
      GROUP BY LOWER(TRIM(ep.user_id));", list(assignment$id))
    hours <- extensions$hours[match(user_ids, extensions$user_id)]
    hours[is.na(hours)] <- 0
    remaining <- !user_ids %in% submitted
    missing <- roster[remaining, , drop = FALSE]
    if (!nrow(missing)) return(NULL)
    data.frame(assignmentId = assignment$id, assignmentTitle = assignment$title,
      gradebookKey = assignment$gradebookKey %||% NA_character_, courseId = assignment$courseId,
      externalId = missing$user_id, studentEmail = "", studentName = missing$display_name,
      status = ifelse(now >= due + 3600 * hours[remaining], "missing", "initial_submission_pending"),
      score = 0, maxPoints = 100, gradePct = 0,
      gradeSource = "missing_initial_submission", stringsAsFactors = FALSE)
  })
  synthetic <- do.call(rbind, synthetic)
  if (is.null(synthetic)) return(rows)
  if (!nrow(rows)) return(synthetic)
  for (nm in setdiff(names(synthetic), names(rows))) rows[[nm]] <- NA
  for (nm in setdiff(names(rows), names(synthetic))) synthetic[[nm]] <- NA
  rbind(rows, synthetic[, names(rows), drop = FALSE])
}

write_worker_grade <- function(row, policy, uid, item, course, title, protected_item,
                               course_where, course_params, query, execute, upsert) {
  missing_note <- "Cloudflare: Missing initial submission"
  where <- paste("LOWER(user_id)=LOWER(?) AND LOWER(assignment_name)=LOWER(?) AND", course_where)
  params <- c(list(uid, item), course_params)
  score <- suppressWarnings(as.numeric(row$score[1] %||% NA_real_))
  max_points <- suppressWarnings(as.numeric(row$maxPoints[1] %||% 100))

  if (identical(row$gradeSource[1], "missing_initial_submission")) {
    pct <- suppressWarnings(as.numeric(row$gradePct[1]))
    if (identical(row$status[1], "initial_submission_pending")) {
      cleared <- execute(paste0("DELETE FROM student_grades WHERE ", where, " AND week_tag=? AND grade_pct=0;"),
        c(params, list(missing_note)))
      return(if (cleared) "synced" else character(0))
    }
    if (!identical(row$status[1], "missing") || !isTRUE(pct == 0))
      return(character(0))
    inserted <- execute(paste0(
      "INSERT INTO student_grades(user_id,assignment_name,score,max_score,grade_pct,week_tag,course)
       SELECT ?,?,0,?,0,?,? WHERE NOT EXISTS (SELECT 1 FROM student_grades WHERE ", where,
      ") ON CONFLICT DO NOTHING;"),
      c(list(uid, item, max_points, missing_note, course), params))
    return(if (inserted) "synced" else "skipped")
  }

  grade <- worker_gradebook_pct(row, policy)
  existing <- query(paste0("SELECT week_tag, grade_pct FROM student_grades WHERE ", where, ";"), params)
  automatic <- existing$week_tag %in% missing_note & existing$grade_pct %in% 0
  if (protected_item && any(!automatic) && is.finite(grade)) return("skipped")
  if (any(automatic)) {
    # Match the note and score again at write time in case another session edited the grade.
    automatic_where <- paste0(where, " AND week_tag=? AND grade_pct=0;")
    automatic_params <- c(params, list(missing_note))
    if (is.finite(grade)) {
      changed <- execute(paste0(
        "UPDATE student_grades SET score=?,max_score=?,grade_pct=?,week_tag=?,uploaded_at=CURRENT_TIMESTAMP WHERE ",
        automatic_where), c(list(score, max_points, grade, title), automatic_params))
      return(if (changed) "synced" else "skipped")
    }
    if (nzchar(row$scanVerifiedAt[1] %||% "")) {
      # Under final-score policy the verified PDF clears the zero while corrections are pending.
      cleared <- execute(paste0("DELETE FROM student_grades WHERE ", automatic_where), automatic_params)
      return(if (cleared) "synced" else "skipped")
    }
  }
  if (!is.finite(grade)) return(character(0))
  if (upsert(uid, item, score, max_points, grade, title, course) < 0L)
    stop("Could not save a Cloudflare grade.")
  "synced"
}

assignment_review_assignment <- function(assignment_id) {
  assignment_review_get(paste0("/api/admin/review/assignments/",
                               utils::URLencode(as.character(assignment_id), reserved=TRUE)))
}
