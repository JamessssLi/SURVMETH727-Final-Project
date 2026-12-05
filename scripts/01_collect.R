# Run from the project root. All data and request journals stay under data/private.
if (dir.exists(".R-library")) .libPaths(c(".R-library", .libPaths()))
source("config/analysis.R")
source("scripts/reddit_archive.R")

archive_settings <- function() {
  c(collection, list(
    subreddit = analysis$subreddit,
    start = as.numeric(analysis$start_utc),
    end = as.numeric(analysis$end_utc),
    flairs = analysis$flairs
  ))
}

archive_days <- function(settings) {
  stopifnot(settings$start %% 86400 == 0, settings$end %% 86400 == 0,
            settings$end > settings$start)
  seq(settings$start, settings$end - 86400, by = 86400)
}

archive_query <- function(after, before, limit, fields) {
  list(after = after, before = before, limit = limit, fields = paste(fields, collapse = ","))
}

now_seconds <- function() as.numeric(Sys.time())

file_sha256 <- function(path) {
  connection <- file(path, "rb")
  on.exit(close(connection))
  unclass(as.character(openssl::sha256(connection)))
}

write_json_atomic <- function(value, path) {
  temp <- tempfile(".write-", tmpdir = dirname(path))
  jsonlite::write_json(value, temp, pretty = TRUE, auto_unbox = TRUE,
                       null = "null", digits = NA)
  if (!file.rename(temp, path)) stop("Could not publish ", path)
}

attempt_dirs <- function(parent) {
  paths <- sort(list.files(parent, "^attempt_[0-9]{5}$", full.names = TRUE))
  stopifnot(identical(basename(paths), sprintf("attempt_%05d", seq_along(paths))))
  paths
}

read_attempt <- function(path, query) {
  meta <- jsonlite::read_json(file.path(path, "request.json"), simplifyVector = TRUE)
  stopifnot(isTRUE(all.equal(meta$query, query)))
  if (!is.null(meta$http_status)) {
    body <- file.path(path, "response.json")
    if (!identical(file_sha256(body), meta$response_sha256)) {
      stop("Raw response checksum disagrees with request journal: ", path)
    }
    meta$body <- body
  }
  meta
}

request_page <- function(parent, index, query, settings) {
  Sys.sleep(settings$delay_seconds)
  started <- now_seconds()
  req <- httr2::request(settings$endpoint) |>
    httr2::req_url_query(subreddit = settings$subreddit, sort = "asc", !!!query) |>
    httr2::req_timeout(settings$timeout_seconds) |>
    httr2::req_error(is_error = function(resp) FALSE)
  response <- tryCatch(httr2::req_perform(req), error = identity)

  stage <- tempfile(".attempt-", tmpdir = parent)
  dir.create(stage)
  meta <- list(query = query, requested_at_utc = utc_stamp(started),
               completed_at = now_seconds(), http_status = NULL, retry_after = NULL,
               error = NULL, response_sha256 = NULL)
  if (inherits(response, "error")) {
    meta$error <- conditionMessage(response)
  } else {
    meta$http_status <- httr2::resp_status(response)
    body <- file.path(stage, "response.json")
    writeBin(httr2::resp_body_raw(response), body)
    meta$response_sha256 <- file_sha256(body)
    if (meta$http_status %in% c(429L, 503L)) {
      delays <- suppressWarnings(c(
        httr2::resp_retry_after(response),
        as.numeric(httr2::resp_header(response, "X-RateLimit-Reset")),
        as.numeric(httr2::resp_header(response, "X-RateLimit-Reset-At")) - meta$completed_at
      ))
      meta$retry_after <- max(c(0, delays[is.finite(delays)]))
    }
  }
  write_json_atomic(meta, file.path(stage, "request.json"))
  path <- file.path(parent, sprintf("attempt_%05d", index))
  if (file.exists(path) || !file.rename(stage, path)) {
    stop("Attempt already exists or cannot be committed: ", path)
  }
  path
}

page_outcome <- function(meta, settings) {
  status <- meta$http_status
  if (is.null(status)) return(list(reason = "transport_error", retryable = TRUE))
  if (status != 200L) {
    timed_out <- status == 422L && any(grepl(
      "timeout|timed out", readLines(meta$body, warn = FALSE, encoding = "UTF-8"),
      ignore.case = TRUE
    ))
    return(list(reason = paste0("http_", status),
                retryable = timed_out || status %in% c(429L, 500L, 502L, 503L, 504L)))
  }

  rows <- tryCatch(read_archive_page(meta$body, settings$subreddit), error = identity)
  if (inherits(rows, "error")) return(list(reason = "invalid_response", retryable = FALSE))
  if (nrow(rows) > meta$query$limit) {
    return(list(reason = "page_exceeds_limit", retryable = FALSE, returned = nrow(rows)))
  }
  list(reason = "received", retryable = FALSE, rows = rows, returned = nrow(rows))
}

run_journal <- function(parent, bounds, settings, online, probe = FALSE) {
  paths <- attempt_dirs(parent)
  log <- list()
  accepted <- list()
  page <- 1L
  after <- bounds[1] - 1
  boundary_ids <- character()
  seen_ids <- character()
  reason <- "not_started"
  last <- NULL
  consecutive <- 0L
  target_second <- NULL
  target_id <- NULL

  repeat {
    query <- if (probe) {
      # Find one live second, include it with slack, then test both exact bounds.
      fields <- c("id", "subreddit", "created_utc")
      if (page == 1L) archive_query(after, bounds[2], 1L, fields) else {
        archive_query(target_second - (page != 3L), target_second + (page != 4L),
                      settings$page_size, fields)
      }
    } else archive_query(after, bounds[2], settings$page_size, settings$fields)

    index <- length(log) + 1L
    if (index <= length(paths)) {
      path <- paths[index]
    } else {
      if (!online || consecutive >= settings$max_attempts) break
      if (!is.null(last)) {
        wait_until <- last$completed_at + max(last$retry_after, 5 * 2^(consecutive - 1L))
        if (wait_until - now_seconds() > 120) break
        Sys.sleep(max(0, wait_until - now_seconds() - settings$delay_seconds))
      }
      path <- request_page(parent, index, query, settings)
      consecutive <- consecutive + 1L
    }

    meta <- read_attempt(path, query)
    outcome <- page_outcome(meta, settings)
    reason <- outcome$reason
    if (identical(reason, "received")) {
      rows <- outcome$rows
      times <- rows$created_utc
      if (probe) {
        reason <- "next_page"
        if (page == 1L) {
          if (length(times) == 1L && times > query$after && times < query$before) {
            target_second <- times[[1L]]
            target_id <- rows$id[[1L]]
          } else reason <- "probe_no_reference_second"
        } else if (page == 2L && (!target_id %in% rows$id || any(times != target_second))) {
          reason <- "probe_reference_missing_or_inclusive"
        } else if (page >= 3L && length(times)) {
          reason <- "probe_boundary_not_exclusive"
        } else if (page == 4L) reason <- "bounds_confirmed"
      } else if (any(times <= query$after | times >= query$before)) {
        reason <- "outside_request_bounds"
      } else if (!all(boundary_ids %in% rows$id[times == query$after + 1]) ||
                 any(rows$id %in% seen_ids & !rows$id %in% boundary_ids)) {
        reason <- "inconsistent_overlap"
      } else {
        rows$raw_file <- rep(file.path(basename(path), "response.json"), nrow(rows))
        rows$raw_row <- seq_len(nrow(rows))
        accepted[[length(accepted) + 1L]] <- rows
        if (!nrow(rows)) reason <- "empty_page" else if (nrow(rows) < query$limit) {
          reason <- "short_page"
        } else {
          next_after <- tail(times, 1L) - 1
          if (next_after <= after) reason <- "saturated_second_or_stalled" else if (
              page >= settings$max_pages_per_day) {
            reason <- "page_limit"
          } else {
            after <- next_after
            boundary_ids <- rows$id[times == after + 1]
            seen_ids <- union(seen_ids, rows$id)
            reason <- "next_page"
          }
        }
      }
    }

    log[[index]] <- data.frame(
      window_start = utc_stamp(bounds[1]), window_end = utc_stamp(bounds[2]),
      page = page, attempt = index,
      retry = if (index == 1L || log[[index - 1L]]$page != page) 0L else log[[index - 1L]]$retry + 1L,
      after = query$after, before = query$before, requested_at_utc = meta$requested_at_utc,
      http_status = if (is.null(meta$http_status)) NA_integer_ else meta$http_status,
      returned = if (is.null(outcome$returned)) NA_integer_ else outcome$returned,
      reason = reason, detail = if (is.null(meta$error)) "" else meta$error,
      raw_file = if (is.null(meta$body)) "" else file.path(basename(path), "response.json")
    )
    if (reason == "next_page") {
      page <- page + 1L
      last <- NULL
      consecutive <- 0L
      reason <- "awaiting_next_page"
    } else if (outcome$retryable) {
      last <- meta
    } else break
  }

  if (length(log) < length(paths)) stop("Unexpected journal entries after termination: ", parent)
  list(reason = reason, log = dplyr::bind_rows(log), rows = dplyr::bind_rows(accepted),
       network_blocked = reason %in% c("transport_error", "http_429", "http_503"))
}

audit_archive <- function(run_dir, settings, online = FALSE) {
  days <- archive_days(settings)
  probe_dir <- file.path(run_dir, "boundary")
  win_dir <- file.path(run_dir, "windows")
  if (online) {
    dir.create(probe_dir, showWarnings = FALSE)
    dir.create(win_dir, showWarnings = FALSE)
  }
  probe <- run_journal(probe_dir, c(settings$start, settings$end), settings, online, probe = TRUE)
  if (online) message("Boundary probe: ", probe$reason)
  can_request <- online && probe$reason == "bounds_confirmed"

  periods <- lapply(days, function(day) {
    date <- substr(utc_stamp(day), 1L, 10L)
    path <- file.path(win_dir, date)
    if (can_request) dir.create(path, showWarnings = FALSE)
    result <- run_journal(path, c(day, day + 86400), settings, can_request)
    if (nrow(result$log)) {
      has_body <- nzchar(result$log$raw_file)
      result$log$raw_file[has_body] <- file.path("windows", date, result$log$raw_file[has_body])
    }
    if (nrow(result$rows)) {
      result$rows$raw_file <- file.path("windows", date, result$rows$raw_file)
    }
    if (can_request) message(date, ": ", result$reason, " (", nrow(result$rows), " rows)")
    if (result$network_blocked) can_request <<- FALSE
    result
  })
  if (nrow(probe$log)) {
    has_body <- nzchar(probe$log$raw_file)
    probe$log$raw_file[has_body] <- file.path("boundary", probe$log$raw_file[has_body])
  }

  complete <- c("short_page", "empty_page")
  windows <- data.frame(
    window_start = utc_stamp(days), window_end = utc_stamp(days + 86400),
    reason = vapply(periods, `[[`, character(1), "reason"),
    raw_rows = vapply(periods, function(period) nrow(period$rows), integer(1)),
    unique_posts = vapply(periods, function(period) length(unique(period$rows[["id"]])), integer(1))
  )
  rows <- dplyr::bind_rows(lapply(periods, `[[`, "rows"))
  posts <- rows[!duplicated(rows[["id"]]), , drop = FALSE]
  target_counts <- table(factor(posts[["link_flair_text"]], levels = settings$flairs))
  if (length(posts[["created_utc"]])) {
    coverage <- utc_stamp(range(posts[["created_utc"]]))
  } else coverage <- c(NA_character_, NA_character_)
  list(
    complete = probe$reason == "bounds_confirmed" && all(windows$reason %in% complete) &&
      all(target_counts > 0L) && sum(windows$unique_posts) == nrow(posts),
    boundary = probe$reason, windows = windows, rows = rows,
    totals = list(raw_rows = nrow(rows), unique_posts = nrow(posts),
                  first_post_utc = coverage[1], last_post_utc = coverage[2],
                  target_flairs = as.list(setNames(as.integer(target_counts), names(target_counts)))),
    requests = dplyr::bind_rows(probe$log, dplyr::bind_rows(lapply(periods, `[[`, "log")))
  )
}

archive_files <- function(run_dir) {
  files <- list.files(run_dir, recursive = TRUE)
  files <- files[files == "run.json" |
                   grepl("^(windows/[0-9-]+|boundary)/attempt_[0-9]{5}/(request|response)[.]json$", files)]
  data.frame(path = files, sha256 = vapply(file.path(run_dir, files), file_sha256,
                                          character(1), USE.NAMES = FALSE))
}

write_archive_audits <- function(run_dir, audit) {
  for (table in c("requests", "windows")) {
    path <- file.path(run_dir, paste0(table, ".csv"))
    temp <- tempfile(".audit-", tmpdir = run_dir)
    readr::write_csv(audit[[table]], temp, na = "")
    if (!file.rename(temp, path)) stop("Could not publish ", path)
  }
}

collection_run_dir <- function(run_id) {
  if (length(run_id) != 1L || !grepl("^run_[0-9]{8}T[0-9]{6}Z$", run_id)) {
    stop("Expected a collection ID in the form run_YYYYMMDDTHHMMSSZ.")
  }
  file.path("data", "private", "collection", run_id)
}

verify_archive_manifest <- function(run_dir, run, audit) {
  manifest <- jsonlite::read_json(file.path(run_dir, "manifest.json"), simplifyVector = TRUE)
  stopifnot(audit$complete, identical(manifest$run_id, basename(run_dir)),
            isTRUE(all.equal(manifest$run, run)),
            identical(manifest$boundary, audit$boundary),
            isTRUE(all.equal(manifest$files, archive_files(run_dir))),
            isTRUE(all.equal(manifest$windows, audit$windows)),
            isTRUE(all.equal(manifest$totals, audit$totals)))
}

collection_main <- function(args) {
  if (identical(args, "pilot")) {
    check_pilot("reddit_data_check/run_20261105T062228Z", analysis)
    return(TRUE)
  }
  if (length(args) != 2L || !args[1] %in% c("collect", "audit")) {
    stop("Usage: Rscript scripts/01_collect.R pilot | (collect|audit) run_YYYYMMDDTHHMMSSZ")
  }

  run_dir <- collection_run_dir(args[2])
  run_file <- file.path(run_dir, "run.json")
  frozen <- file.path(run_dir, "manifest.json")
  online <- args[1] == "collect" && !file.exists(frozen)
  if (!file.exists(run_file) && online) {
    dir.create(dirname(run_dir), recursive = TRUE, showWarnings = FALSE)
    temp_run <- tempfile(".run-", tmpdir = dirname(run_dir))
    dir.create(temp_run)
    write_json_atomic(list(settings = archive_settings(), started_at_utc = utc_stamp(now_seconds())),
                      file.path(temp_run, "run.json"))
    if (!suppressWarnings(file.rename(temp_run, run_dir)) && !file.exists(run_file)) {
      stop("Could not initialize ", run_dir)
    }
  }
  run <- jsonlite::read_json(run_file, simplifyVector = TRUE)
  if (online && !isTRUE(all.equal(run$settings, archive_settings()))) {
    stop("Current configuration differs from the saved run; use a new run ID.")
  }

  audit <- audit_archive(run_dir, run$settings, online)
  if (online) {
    write_archive_audits(run_dir, audit)
    if (audit$complete) {
      write_json_atomic(list(
        run_id = args[2], run = run, frozen_at_utc = utc_stamp(now_seconds()),
        boundary = audit$boundary, windows = audit$windows, totals = audit$totals,
        files = archive_files(run_dir)
      ), frozen)
    }
  }
  if (file.exists(frozen)) {
    verify_archive_manifest(run_dir, run, audit)
  }
  print(audit$totals)
  print(table(audit$windows$reason))
  if (!audit$complete) {
    print(audit$windows[!audit$windows$reason %in% c("short_page", "empty_page"), ], row.names = FALSE)
  }
  message(run_dir, if (file.exists(frozen)) ": frozen manifest verified" else ": no frozen manifest")
  audit$complete && file.exists(frozen)
}

if (sys.nframe() == 0L && !collection_main(commandArgs(trailingOnly = TRUE))) quit(status = 1L)

