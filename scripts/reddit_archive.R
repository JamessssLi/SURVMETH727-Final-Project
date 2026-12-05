# Shared response reader for the pilot, collection audit, and sample preparation.
read_archive_page <- function(path, subreddit) {
  response <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  records <- response$data
  if (!is.null(response$error) || !is.list(records) || !is.null(names(records))) {
    stop("Expected a JSON response with a data array.", call. = FALSE)
  }

  read_field <- function(field, missing) {
    vapply(records, function(record) {
      value <- record[[field]]
      if (is.null(value)) missing else value
    }, missing, USE.NAMES = FALSE)
  }
  posts <- data.frame(
    id = read_field("id", NA_character_),
    subreddit = read_field("subreddit", NA_character_),
    created_utc = read_field("created_utc", NA_real_),
    link_flair_text = read_field("link_flair_text", NA_character_),
    title = read_field("title", NA_character_),
    selftext = read_field("selftext", NA_character_)
  )
  if (anyNA(posts$id) || any(!nzchar(posts$id)) || anyDuplicated(posts$id) ||
      anyNA(posts$subreddit) || any(posts$subreddit != subreddit) ||
      any(!is.finite(posts$created_utc)) || any(posts$created_utc != floor(posts$created_utc)) ||
      is.unsorted(posts$created_utc)) {
    stop("Invalid post IDs, subreddit, timestamps, or page order.", call. = FALSE)
  }
  posts
}

utc_stamp <- function(seconds) {
  format(as.POSIXct(seconds, origin = "1970-01-01", tz = "UTC"),
         "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

check_pilot <- function(run_dir, analysis) {
  log <- readr::read_csv(file.path(run_dir, "request_log.csv"), show_col_types = FALSE)
  pages <- lapply(file.path(run_dir, log$raw_file), read_archive_page, analysis$subreddit)
  rows <- dplyr::bind_rows(pages)
  stopifnot(identical(log$page, as.numeric(seq_len(nrow(log)))),
            all(log$http_status == 200), all(log$returned == vapply(pages, nrow, integer(1))),
            all(rows$created_utc >= as.numeric(analysis$start_utc)),
            all(rows$created_utc < as.numeric(analysis$end_utc)))

  posts <- rows[!duplicated(rows$id), ]
  target <- posts$link_flair_text %in% analysis$flairs
  body_available <- !(trimws(posts$selftext) %in% c(NA, "", "[removed]", "[deleted]"))
  title_available <- !is.na(posts$title) & nzchar(trimws(posts$title))
  usable <- posts[target & body_available & title_available, ]
  expected <- readr::read_csv(file.path(run_dir, "posts_usable.csv"),
    col_types = readr::cols_only(id = "c", title = "c", selftext = "c"), trim_ws = FALSE)
  quality <- readr::read_csv(file.path(run_dir, "quality_summary.csv"), show_col_types = FALSE)
  n_by_flair <- table(factor(usable$link_flair_text, levels = analysis$flairs))
  fields_match <- vapply(c("id", "title", "selftext"), function(field) {
    identical(enc2utf8(usable[[field]]), enc2utf8(expected[[field]]))
  }, logical(1))
  stopifnot(nrow(rows) == 1500L, nrow(posts) == 1486L, sum(target) == 283L,
            nrow(usable) == 232L, all(n_by_flair == c(100L, 51L, 81L)),
            all(n_by_flair == quality$usable_posts[match(names(n_by_flair), quality$link_flair_text)]),
            all(fields_match), all(validUTF8(na.omit(c(rows$title, rows$selftext)))))
  cat("Pilot:", nrow(rows), "rows;", nrow(posts), "unique posts;", sum(target),
      "target flairs;", nrow(usable), "usable posts. UTF-8 and saved fields match.\n")
  print(n_by_flair)
  invisible(usable)
}
