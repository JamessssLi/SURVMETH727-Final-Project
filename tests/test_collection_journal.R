# Offline regression checks for resuming a partial day and refusing incomplete coverage.
source("scripts/01_collect.R")
settings <- archive_settings()
settings$page_size <- 3L
settings$max_pages_per_day <- 4L
start <- settings$start
stop_at <- start + 86400
query <- function(after) archive_query(after, stop_at, settings$page_size, settings$fields)
rows <- function(t, ids) lapply(seq_along(ids), function(i) list(
  id = ids[i], subreddit = settings$subreddit, created_utc = start + t[i],
  title = "Synthetic title", selftext = "Synthetic body", link_flair_text = "Debt"
))
commit <- function(parent, index, q, records = NULL, status = 200L) {
  path <- file.path(parent, sprintf("attempt_%05d", index))
  dir.create(path)
  raw <- file.path(path, "response.json")
  if (!is.null(status)) write_json_atomic(list(data = records), raw)
  write_json_atomic(list(query = q, http_status = status, requested_at_utc = utc_stamp(start),
                         completed_at = start, error = if (is.null(status)) "test timeout",
                         response_sha256 = if (!is.null(status)) file_sha256(raw)),
                    file.path(path, "request.json"))
  invisible(path)
}
new_dir <- function() {
  d <- tempfile()
  dir.create(d)
  d
}
replay <- function(d, online = FALSE) run_journal(d, c(start, stop_at), settings, online)
d <- new_dir()
commit(d, 1L, query(start - 1), rows(c(0, 10, 10), c("a", "b", "c")))
partial <- replay(d)
stopifnot(partial$reason == "awaiting_next_page", nrow(partial$rows) == 3L)
commit(d, 2L, query(start + 9), status = NULL)
stopifnot(replay(d)$reason == "transport_error")
calls <- list()
request_page <- function(parent, index, query, settings) {
  calls[[length(calls) + 1L]] <<- list(query = query, index = index)
  if (index == 3L) return(commit(parent, index, query, rows(c(10, 10, 10), c("b", "c", "d"))))
  stop("An unexpected extra request was issued.")
}
saturated <- replay(d, TRUE)
stopifnot(saturated$reason == "saturated_second_or_stalled", length(calls) == 1L,
          calls[[1]]$index == 3L, identical(saturated$log$retry, c(0L, 0L, 1L)),
          nrow(saturated$rows) == 6L, length(unique(saturated$rows$id)) == 4L)

d <- new_dir()
commit(d, 1L, query(start - 1), rows(c(0, 10, 10), c("a", "b", "c")))
commit(d, 2L, query(start + 9), rows(c(10, 10, 30), c("b", "c", "d")))
path <- commit(d, 3L, query(start + 29), rows(30, "d"))
complete <- replay(d)
stopifnot(complete$reason == "short_page", nrow(complete$rows) == 7L,
          identical(unique(complete$rows$id), c("a", "b", "c", "d")))
writeLines('{"data":[]}', file.path(path, "response.json"))
stopifnot(inherits(tryCatch(replay(d), error = identity), "error"))

d <- new_dir()
commit(d, 1L, query(start - 1), rows(c(0, 10, 10), c("a", "b", "c")))
commit(d, 2L, query(start + 9), rows(c(10, 12), c("b", "d")))
stopifnot(replay(d)$reason == "inconsistent_overlap")
settings$max_pages_per_day <- 1L
d <- new_dir()
commit(d, 1L, query(start - 1), rows(c(0, 10, 10), c("a", "b", "c")))
stopifnot(replay(d)$reason == "page_limit")
d <- new_dir()
commit(d, 1L, query(start - 1), rows(numeric(), character()))
stopifnot(replay(d)$reason == "empty_page")
d <- new_dir()
commit(d, 1L, query(start - 1), rows(86400, "a"))
stopifnot(replay(d)$reason == "outside_request_bounds")
cat("Synthetic journal tests passed.\n")

