# =============================================================================
#  Ignore chosen MERMAID validation warnings in bulk: a step-by-step walkthrough
#   NOTE: THIS VERSION HAS SETTINGS FOR A DEMO PROJECT FOR TESTING
# =============================================================================
#
# WHAT THIS IS FOR
#   When you validate a record in MERMAID Collect, it can show warnings (for example
#   "too few observations"). Every warning has to be fixed or ignored before the record
#   can be submitted. Collect lets you ignore warnings one record at a time. If you have
#   many records with the same expected warning, this script does it for you, using the
#   MERMAID API.
#
# PLEASE READ FIRST
#   Ignoring a warning normally means a person looked at it and accepted it. Data
#   submitted this way looks exactly like data that was reviewed record by record.
#   Ignoring warnings in bulk is your choice, made at the expense of data quality. Only
#   ignore warnings you have decided are expected for YOUR data. Errors can never be
#   ignored, and this script never tries to.
#
# HOW TO USE IT (read top to bottom; run each section with Ctrl/Cmd + Enter)
#   PART 1  Fill in your settings.
#   PART 2  The functions, one at a time. Each has a plain-language description and a
#           "TRY IT" line that only READS from MERMAID, so it is safe to run.
#   PART 3  Use them step by step on your own project.
#   Nothing in your project changes until you set make_changes <- TRUE in Part 1.
#   Do not source() this whole file in one go; the point is to look at each step.
#
# WHAT THE SCRIPT TOUCHES
#   Only YOUR OWN records in Collecting (MERMAID only returns records you own), in the
#   one project you name. For imported data, run it as the person who imported it.
#
# BEFORE YOU START (once)
#   install.packages(c("httr", "jsonlite"))
#   remotes::install_github("data-mermaid/mermaidr")      # used for signing in
#   Try it on a small test project first, not on data you can't easily redo.


# =============================================================================
# PART 1: YOUR SETTINGS (edit these)
# =============================================================================

# The project's id: the long code in the project's address in MERMAID Collect.
project_id <- "4c5f8a35-0829-441d-a0a2-2cf590d9a833" #Demo project called "Demo - Iain Caldwell (1)"

# The warnings you have decided to ignore, by code. Run Parts 2 and 3 (steps 1-3) first
# to see which codes your records have. Examples: "too_few_observations", "low_density",
# "max_fish_size", "similar_date_sample_unit".
codes_to_ignore <- c("too_few_observations", "max_fish_size",
                     "len_surveyed_out_of_range", "similar_date_sample_unit")

# Only work on one protocol? e.g. "fishbelt". Leave as NULL for all protocols.
protocol_filter <- NULL

# SAFETY SWITCHES. Leave both FALSE while you look around and preview.
make_changes   <- TRUE   # TRUE = validate records and ignore the chosen warnings
submit_records <- TRUE   # TRUE (with make_changes) = also SUBMIT records that become valid.
# Submitting moves records out of Collecting and cannot be undone.

# Signing in: by default a browser window asks you to log in to MERMAID (via mermaidr).
# Alternatively set an API key for the session:  Sys.setenv(MERMAID_API_KEY = "...")
# To use a different server (e.g. a test server):  Sys.setenv(MERMAID_API_URL = "https://.../v1")


# =============================================================================
# PART 2: THE FUNCTIONS, ONE AT A TIME
# Run each block to define the function, then its TRY IT line to see what it does.
# =============================================================================

# ---- Function 0: load the packages ----
library(httr)
library(jsonlite)

# Small helper: "use b if a is missing".
`%||%` <- function(a, b) if (is.null(a)) b else a


# ---- Function 1: api_url() ----
# The address of the MERMAID API. Uses the public server unless you set MERMAID_API_URL.
api_url <- function() sub("/+$", "", Sys.getenv("MERMAID_API_URL", "https://api.datamermaid.org/v1"))

api_url()   # TRY IT


# ---- Function 2: auth_config() ----
# How the script proves who you are. If MERMAID_API_KEY is set it uses that; otherwise it
# uses your mermaidr login (a browser window may open the first time).
auth_config <- function() {
  key <- Sys.getenv("MERMAID_API_KEY")
  if (nzchar(key)) {
    return(add_headers(Authorization = paste("Bearer", key)))
  }
  mermaidr::mermaid_token()
}

invisible(auth_config()); message("Sign-in OK")   # TRY IT


# ---- Function 3: mermaid_call() ----
# Sends one request to the MERMAID API and returns the answer as an R list.
# If the server is busy (429/502/503/504) it waits and tries again, up to 5 times.
# If something is wrong (wrong project, no permission...) it stops with a clear message.
# Everything else below is built on this function.
mermaid_call <- function(method, path, body = NULL) {
  url <- if (startsWith(path, "http")) path else paste0(api_url(), "/", path)
  json <- if (is.null(body)) NULL else toJSON(body, auto_unbox = TRUE, null = "null", digits = NA)
  for (attempt in 1:5) {
    res <- VERB(method, url, auth_config(), content_type_json(), accept_json(),
                user_agent("ignore_warnings.R"), body = json)
    if (!status_code(res) %in% c(429, 502, 503, 504)) break
    wait <- suppressWarnings(as.numeric(headers(res)[["retry-after"]]))
    Sys.sleep(if (length(wait) == 1 && !is.na(wait)) wait else 2^attempt)
  }
  text <- content(res, as = "text", encoding = "UTF-8")
  if (http_error(res)) {
    stop(sprintf("%s %s failed (%s): %s", method, url, status_code(res), substr(text, 1, 500)), call. = FALSE)
  }
  # simplifyVector = FALSE keeps the JSON structure exactly, so it can be sent back unchanged.
  fromJSON(text, simplifyVector = FALSE)
}

first_page <- mermaid_call("GET", sprintf("projects/%s/collectrecords/?limit=1", project_id)); names(first_page)   # TRY IT


# ---- Function 4: list_collect_records() ----
# Gets ALL of your records in Collecting for the project, page by page.
# Each record holds its data plus its validation results (record$validations).
list_collect_records <- function(project, protocol = NULL) {
  out <- list()
  page <- mermaid_call("GET", sprintf("projects/%s/collectrecords/?limit=100", project))
  repeat {
    out <- c(out, page$results)
    if (is.null(page[["next"]])) break
    page <- mermaid_call("GET", page[["next"]])
  }
  if (!is.null(protocol)) {
    out <- Filter(function(r) identical(r$data$protocol, protocol), out)
  }
  out
}

records <- list_collect_records(project_id, protocol_filter); length(records)   # TRY IT


# ---- Function 5: record_status() ----
# A record's overall validation status: "ok", "warning", "error", "stale" (edited since it
# was last validated) or NA (never validated).
record_status <- function(record) {
  s <- record$validations$status
  if (is.null(s)) NA_character_ else s
}

record_status(records[[1]])   # TRY IT


# ---- Functions 6 and 7: is_result() and all_results() ----
# A record's validation results are stored as a tree: some under "$record" (about the whole
# record), some per field, some per observation. A single result has a status (ok, warning,
# error or ignore), a code (e.g. "too_few_observations") and a validation_id.
# is_result() recognises a single result; all_results() collects every result, wherever it
# sits in the tree, into one flat list.
is_result <- function(x) is.list(x) && !is.null(x$validation_id) && !is.null(x$status)

all_results <- function(node) {
  if (is_result(node)) return(list(node))
  if (is.list(node)) return(do.call(c, c(list(list()), lapply(node, all_results))))
  list()
}

length(all_results(records[[1]]$validations$results))   # TRY IT


# ---- Function 8: summarise_codes() ----
# Counts the warnings (or errors) in your records by code, so you can decide what to ignore.
summarise_codes <- function(records, status) {
  codes <- unlist(lapply(records, function(r) {
    vapply(Filter(function(x) identical(x$status, status), all_results(r$validations$results)),
           function(x) if (is.null(x$code)) NA_character_ else x$code, "")
  }))
  if (length(codes) == 0) {
    message("  (none)")
    return(invisible(NULL))
  }
  print(sort(table(codes), decreasing = TRUE))
}

summarise_codes(records, "warning")   # TRY IT


# ---- Function 9: summarise_records() ----
# One row per record: its id, protocol, date, status, which warning and error codes it has,
# and how many warnings are already ignored. Handy for checking before and after.
summarise_records <- function(records) {
  if (length(records) == 0) return(data.frame())
  rows <- lapply(records, function(r) {
    results <- if (is.null(r$validations$results)) list() else all_results(r$validations$results)
    codes_with_status <- function(status) {
      hits <- Filter(function(x) identical(x$status, status), results)
      paste(sort(unique(unlist(lapply(hits, function(x) x$code)))), collapse = ", ")
    }
    data.frame(id = r$id,
               protocol = r$data$protocol %||% NA_character_,
               sample_date = r$data$sample_event$sample_date %||% NA_character_,
               status = record_status(r),
               warnings = codes_with_status("warning"),
               errors = codes_with_status("error"),
               ignored = length(Filter(function(x) identical(x$status, "ignore"), results)),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

summarise_records(records)   # TRY IT


# ---- Function 10: records_needing_validation() ----
# Records that have never been validated, or were edited since. They have no current
# validation results, so their warnings can't be ignored until they are validated.
records_needing_validation <- function(records) {
  needs <- vapply(records, function(r) is.na(record_status(r)) || record_status(r) == "stale", TRUE)
  vapply(records[needs], function(r) r$id, "")
}

records_needing_validation(records)   # TRY IT


# ---- Function 11: ignore_in_tree() ----
# THE KEY STEP. Walks through one record's results tree and changes the status of each
# WARNING whose code you chose from "warning" to "ignore". It changes nothing else: errors,
# other warnings, and each result's code and validation_id stay exactly as they were
# (MERMAID needs those to recognise the warning next time). Returns the changed tree and
# how many warnings were changed. This only edits a copy in R; nothing is sent to MERMAID.
ignore_in_tree <- function(node, codes) {
  if (is_result(node)) {
    if (identical(node$status, "warning") && isTRUE(node$code %in% codes)) {
      node$status <- "ignore"
      return(list(node = node, n = 1L))
    }
    return(list(node = node, n = 0L))
  }
  if (is.list(node) && length(node) > 0) {
    n <- 0L
    for (i in seq_along(node)) {
      r <- ignore_in_tree(node[[i]], codes)
      if (r$n > 0) node[[i]] <- r$node
      n <- n + r$n
    }
    return(list(node = node, n = n))
  }
  list(node = node, n = 0L)
}

ignore_in_tree(Filter(function(r) identical(record_status(r), "warning"), records)[[1]]$validations$results, codes_to_ignore)$n   # TRY IT


# ---- Function 12: validate_ids() ----
# Asks MERMAID to validate records (a few at a time, which takes a moment). This updates
# the records' validation results but does not change their data.
validate_ids <- function(project, ids, batch_size = 3) {
  statuses <- character(0)
  for (batch in split(ids, ceiling(seq_along(ids) / batch_size))) {
    res <- mermaid_call("POST", sprintf("projects/%s/collectrecords/validate/", project),
                        list(ids = as.list(batch)))
    statuses <- c(statuses, vapply(res, function(x) x$status, ""))
  }
  statuses
}

if (make_changes) validate_ids(project_id, head(records_needing_validation(records), 3))   # TRY IT


# ---- Function 13: submit_id() ----
# Submits ONE record (MERMAID validates it again first and only submits it if it is "ok").
# Submitting cannot be undone. The script only calls this when submit_records is TRUE.
submit_id <- function(project, id) {
  res <- mermaid_call("POST", sprintf("projects/%s/collectrecords/submit/", project), list(ids = list(id)))
  res[[id]]$status
}


# ---- Function 14: ignore_warnings() ----
# Puts everything together. For up to max_passes rounds it:
#   1. lists your records and validates any that need it;
#   2. ignores the chosen warnings on records whose status is "warning", saves them
#      (the API needs the project id with every save) and validates them again;
#   3. if submit = TRUE, submits every record that is now "ok".
# It repeats because submitting one record can create NEW warnings on others (for example
# "similar_date_sample_unit" appears once a nearby survey at the same site has been
# submitted). It stops when a round changes nothing.
# dry_run = TRUE (the default) only reports what it WOULD do.
# Records with errors, or with warnings you didn't choose, are left in Collecting.
ignore_warnings <- function(project, codes, protocol = NULL, dry_run = TRUE, submit = FALSE,
                            max_passes = 10) {
  stopifnot(is.character(codes), length(codes) > 0)
  started <- Sys.time()
  totals <- c(ignored = 0L, submitted = 0L)
  
  for (pass in seq_len(max_passes)) {
    records <- list_collect_records(project, protocol)
    message(sprintf("Pass %d: %d of your records in Collecting.", pass, length(records)))
    if (length(records) == 0) break
    
    # 1. Validate records that have no current validation (never validated, or edited since).
    ids <- records_needing_validation(records)
    if (length(ids) > 0) {
      if (dry_run) {
        message(sprintf("  %d records need validating first; run with dry_run = FALSE (or mermaid_import_bulk_validate()).", length(ids)))
      } else {
        message(sprintf("  Validating %d records (~%d s)...", length(ids), ceiling(length(ids) / 3)))
        validate_ids(project, ids)
        records <- list_collect_records(project, protocol)
      }
    }
    
    # 2. Ignore chosen warnings.
    changed <- character(0)
    would_be_ok <- 0L
    for (r in Filter(function(r) identical(record_status(r), "warning"), records)) {
      res <- ignore_in_tree(r$validations$results, codes)
      if (res$n == 0) next
      left <- vapply(all_results(res$node), function(x) x$status %in% c("warning", "error"), TRUE)
      if (!any(left)) would_be_ok <- would_be_ok + 1L
      totals["ignored"] <- totals["ignored"] + res$n
      if (!dry_run) {
        r$validations$results <- res$node
        mermaid_call("PATCH", sprintf("projects/%s/collectrecords/%s/", project, r$id),
                     list(project = project, validations = r$validations))
      }
      changed <- c(changed, r$id)
    }
    
    if (dry_run) {
      message(sprintf("  Would ignore %d warnings on %d records; %d of them would then have no warnings or errors.",
                      totals["ignored"], length(changed), would_be_ok))
      message("  Open warnings and errors across your records, by code:")
      message("  warnings:"); summarise_codes(records, "warning")
      message("  errors:"); summarise_codes(records, "error")
      return(invisible(NULL))
    }
    
    # 3. Validate the changed records again.
    if (length(changed) > 0) {
      message(sprintf("  Ignored warnings on %d records; validating them again (~%d s)...",
                      length(changed), ceiling(length(changed) / 3)))
      validate_ids(project, changed)
    }
    
    if (!submit) break
    
    # 4. Submit everything that is now ok.
    records <- list_collect_records(project, protocol)
    ok_ids <- vapply(Filter(function(r) identical(record_status(r), "ok"), records), function(r) r$id, "")
    n_submitted <- 0L
    n_refreshed <- 0L   # records that looked ok but picked up a new warning when submitted
    if (length(ok_ids) > 0) {
      message(sprintf("  Submitting %d valid records (~%d s)...", length(ok_ids), length(ok_ids)))
      for (id in ok_ids) {
        if (identical(submit_id(project, id), "ok")) n_submitted <- n_submitted + 1L else n_refreshed <- n_refreshed + 1L
      }
    }
    totals["submitted"] <- totals["submitted"] + n_submitted
    message(sprintf("  Submitted %d of %d.", n_submitted, length(ok_ids)))
    
    # Stop when nothing changed. A record that failed to submit because a new warning
    # appeared counts as progress, so the next pass can ignore that warning.
    if (length(changed) == 0 && n_submitted == 0 && n_refreshed == 0) break
  }
  
  records <- list_collect_records(project, protocol)
  message(sprintf("Done in %s. Ignored %d warnings; submitted %d records. %d records remain in Collecting.",
                  format(round(difftime(Sys.time(), started), 1)), totals["ignored"], totals["submitted"],
                  length(records)))
  if (length(records) > 0) {
    message("Still open on those records (review in Collect):")
    message("warnings:"); summarise_codes(records, "warning")
    message("errors:"); summarise_codes(records, "error")
  }
  invisible(totals)
}


# =============================================================================
# PART 3: RUN IT ON YOUR PROJECT, STEP BY STEP
# =============================================================================

# ---- Step 1: Check your settings and load your records ----
stopifnot("Set project_id in Part 1" = project_id != "PASTE-YOUR-PROJECT-ID-HERE",
          "Set codes_to_ignore in Part 1" = length(codes_to_ignore) > 0)
records <- list_collect_records(project_id, protocol_filter)
message("Found ", length(records), " of your records in Collecting.")


# ---- Step 2: Look at your records ----
# status: ok / warning / error / stale (edited since last validated) / NA (never validated).
# Records that are stale or NA have no current results yet; Step 4 validates them.
print(summarise_records(records))


# ---- Step 3: Which warnings and errors do you have? ----
# Use this to choose codes_to_ignore in Part 1. Only ignore warnings you have decided are
# expected. Errors must be fixed in Collect.
message("Warnings by code:"); summarise_codes(records, "warning")
message("Errors by code:");   summarise_codes(records, "error")


# ---- Step 4: Validate records that need it ----
ids_to_validate <- records_needing_validation(records)
message(length(ids_to_validate), " records need validating.")
if (length(ids_to_validate) > 0) {
  if (make_changes) {
    validate_ids(project_id, ids_to_validate)
    records <- list_collect_records(project_id, protocol_filter)
    message("Validated. Re-run Steps 2 and 3 to see their warnings.")
  } else {
    message("Skipped (make_changes is FALSE). Set make_changes <- TRUE in Part 1 to validate them.")
  }
}


# ---- Step 5: See what would happen to ONE record ----
with_warnings <- Filter(function(r) identical(record_status(r), "warning"), records)
if (length(with_warnings) > 0) {
  example <- with_warnings[[1]]
  preview <- ignore_in_tree(example$validations$results, codes_to_ignore)
  message("Record ", example$id, ": ", preview$n, " warning(s) would be set to 'ignore'.")
  print(summarise_records(list(example)))
} else {
  message("No records with warnings to preview yet.")
}


# ---- Step 6: Preview for ALL records (changes nothing) ----
ignore_warnings(project_id, codes_to_ignore, protocol_filter, dry_run = TRUE)


# ---- Step 7: Ignore the chosen warnings and validate again ----
# Only runs if make_changes is TRUE. Does not submit.
if (make_changes) {
  totals <- ignore_warnings(project_id, codes_to_ignore, protocol_filter, dry_run = FALSE, submit = FALSE)
} else {
  message("Skipped (make_changes is FALSE). Set make_changes <- TRUE in Part 1 to ignore the warnings.")
}


# ---- Step 8: Check the result ----
# Records whose only warnings were the ones you chose should now be "ok". Records with
# errors, or with warnings you did not choose, keep their status.
records <- list_collect_records(project_id, protocol_filter)
print(summarise_records(records))


# ---- Step 9 (optional): Submit the records that are now ok ----
# Cannot be undone. Needs BOTH make_changes and submit_records set to TRUE in Part 1.
# Submitting can create new warnings on neighbouring records; the loop deals with them,
# but only for the codes in codes_to_ignore.
if (make_changes && submit_records) {
  totals <- ignore_warnings(project_id, codes_to_ignore, protocol_filter, dry_run = FALSE, submit = TRUE)
} else {
  message("Skipped (needs make_changes and submit_records both TRUE).")
}

# ONE-COMMAND VERSION, once you trust it (the same thing as Steps 4-9):
#   ignore_warnings(project_id, codes_to_ignore, protocol_filter, dry_run = FALSE, submit = TRUE)