analysis <- list(
  subreddit = "personalfinance",
  start_utc = as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
  end_utc = as.POSIXct("2026-02-01 00:00:00", tz = "UTC"),
  flairs = c("Debt", "Housing", "Saving"),
  max_posts_per_flair = 200L,
  sample_seed = 727L
)

lexical_settings <- list(min_documents_per_flair = 3L, display_terms = 6L)

collection <- list(
  endpoint = "https://arctic-shift.photon-reddit.com/api/posts/search",
  fields = c("id", "subreddit", "created_utc", "link_flair_text", "title", "selftext"),
  page_size = 100L,
  max_pages_per_day = 100L,
  delay_seconds = 5,
  timeout_seconds = 30,
  max_attempts = 3L
)

validation <- list(
  pilot_run = "run_20261105T062228Z",
  per_flair = 18L,
  comparison_per_flair = 13L,
  split_seed = 5727L,
  blind_order_seed = 6731L,
  labels = c("negative", "neutral", "positive"),
  sentimentr_version = "2.9.0",
  lexicon_version = "1.3.2",
  commonmark_version = "2.0.0",
  stringi_version = "1.8.9"
)
