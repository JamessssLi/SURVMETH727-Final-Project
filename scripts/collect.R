# Run from the repository root. An optional argument points to saved daily API pages.
library(dplyr)
library(httr2)

download_day <- function(start) {
  url <- "https://arctic-shift.photon-reddit.com/api/posts/search"
  after <- start - 1
  pages <- list()
  repeat {
    response <- request(url) |>
      req_url_query(subreddit = "personalfinance", sort = "asc", limit = 100,
                    after = after, before = start + 86400,
                    fields = "id,subreddit,created_utc,link_flair_text,title,selftext") |>
      req_retry(max_tries = 4) |>
      req_perform()
    page <- resp_body_json(response, simplifyVector = TRUE)$data
    if (!length(page)) break
    stopifnot(all(page$created_utc > after), all(page$created_utc < start + 86400))
    pages[[length(pages) + 1]] <- page
    if (nrow(page) < 100) break
    # Repeat the last second so posts with identical timestamps stay together.
    next_time <- max(page$created_utc) - 1
    if (next_time <= after) stop("Pagination stalled")
    after <- next_time
    Sys.sleep(5)
  }
  bind_rows(pages)
}

args <- commandArgs(TRUE)
if (length(args)) {
  files <- list.files(args[1], "^response[.]json$", recursive = TRUE, full.names = TRUE)
  stopifnot(length(files) > 0)
  raw <- bind_rows(lapply(files, function(f) jsonlite::fromJSON(f)$data))
} else {
  start <- as.numeric(as.POSIXct("2026-01-01", tz = "UTC"))
  raw <- bind_rows(lapply(start + (0:30) * 86400, download_day))
}

normalize_post_text <- function(text) {
  stringi::stri_trim_both(
    stringi::stri_replace_all_regex(text, "[\\p{White_Space}\\u200B\\uFEFF]+", " ")
  )
}

clean_lexical_text <- function(text) {
  # Retain visible HTML content and Markdown link labels before removing bare URLs.
  text <- stringi::stri_replace_all_regex(text, "(?s)<!--.*?-->", " ")
  text <- stringi::stri_replace_all_regex(
    text, "(?i)</?[a-z][a-z0-9-]*(?:\\s+[^<>]*?)?\\s*/?>", " "
  )
  text <- vapply(text, function(post) {
    if (is.na(post)) return(NA_character_)
    commonmark::markdown_text(post, extensions = c("strikethrough", "autolink"))
  }, character(1), USE.NAMES = FALSE)
  text <- stringi::stri_replace_all_regex(
    text, "(?i)\\b(?:https?://|www\\.)[^\\s<>\"']*[^\\s<>\"'.,!?;:)\\]}]", " "
  )
  normalize_post_text(text)
}

has_post_text <- function(text) {
  !is.na(text) & stringi::stri_detect_regex(text, "[\\p{L}\\p{N}]")
}

join_post_text <- function(title, body) {
  has_terminal <- stringi::stri_detect_regex(
    title, "[.!?\\u2026\\u3002\\uFF01\\uFF1F][\\p{Pe}\\p{Pf}\"']*$"
  )
  paste0(title, ifelse(has_terminal, " ", ". "), body)
}

topics <- c("Debt", "Housing", "Saving")
posts <- distinct(raw, id, .keep_all = TRUE)
target <- filter(posts, link_flair_text %in% topics)
title <- normalize_post_text(target$title)
body <- normalize_post_text(target$selftext)
clean_title <- clean_lexical_text(target$title)
clean_body <- clean_lexical_text(target$selftext)
missing <- c(NA, "", "[removed]", "[deleted]")
keep <- !tolower(title) %in% missing & !tolower(body) %in% missing &
  has_post_text(clean_title) & has_post_text(clean_body)
eligible <- data.frame(flair = target$link_flair_text, time = target$created_utc,
                       id = target$id, sentiment = join_post_text(title, body),
                       vocabulary = join_post_text(clean_title, clean_body))[keep, ]
eligible <- eligible[order(eligible$time, eligible$id, method = "radix"), ]

sampled <- bind_rows(lapply(seq_along(topics), function(i) {
  group <- filter(eligible, flair == topics[i])
  set.seed(726 + i)
  group[sort(sample.int(nrow(group), 200)), ]
}))
dir.create("private", showWarnings = FALSE)
saveRDS(sampled, "private/sample.rds")
counts <- function(x) as.integer(table(factor(x, levels = topics)))
groups <- data.frame(flair = topics, target_posts = counts(target$link_flair_text),
                     eligible = counts(eligible$flair), sampled_posts = counts(sampled$flair),
                     seed = 727:729)
flow <- c(raw_rows = nrow(raw), overlap_rows = nrow(raw) - nrow(posts),
          unique_posts = nrow(posts), target_flair = nrow(target),
          body_empty = sum(is.na(body) | body == ""),
          body_removed = sum(tolower(body) == "[removed]", na.rm = TRUE),
          body_deleted = sum(tolower(body) == "[deleted]", na.rm = TRUE),
          eligible = nrow(eligible), sampled = nrow(sampled))
write.csv(groups, "private/group_counts.csv", row.names = FALSE)
write.csv(data.frame(step = names(flow), count = flow), "private/flow_counts.csv", row.names = FALSE)
