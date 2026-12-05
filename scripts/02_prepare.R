# Run from the project root with a frozen collection ID.
source("scripts/01_collect.R")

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

prepare_posts <- function(rows, settings) {
  stopifnot(all(grepl("^[a-z0-9]+$", rows$id)), all(rows$subreddit == settings$subreddit),
            all(is.finite(rows$created_utc)), all(rows$created_utc == floor(rows$created_utc)),
            all(validUTF8(na.omit(c(rows$title, rows$selftext, rows$link_flair_text)))))
  posts <- rows[!duplicated(rows$id), ]
  occurrences <- tabulate(match(rows$id, posts$id), nbins = nrow(posts))
  duplicate_ids <- posts$id[occurrences > 1L]
  duplicate_rows <- rows[rows$id %in% duplicate_ids, ]
  duplicate_audit <- dplyr::summarise(dplyr::group_by(duplicate_rows, id),
    raw_occurrences = dplyr::n(),
    kept_raw_file = dplyr::first(raw_file), kept_raw_row = dplyr::first(raw_row),
    flair_conflict = dplyr::n_distinct(link_flair_text) > 1L,
    title_conflict = dplyr::n_distinct(title) > 1L,
    body_conflict = dplyr::n_distinct(selftext) > 1L, .groups = "drop"
  )

  in_window <- posts$created_utc >= as.numeric(settings$start_utc) &
    posts$created_utc < as.numeric(settings$end_utc)
  target <- in_window & posts$link_flair_text %in% settings$flairs
  target_posts <- posts[target, ]
  title <- normalize_post_text(target_posts$title)
  body <- normalize_post_text(target_posts$selftext)
  lexical_title <- clean_lexical_text(target_posts$title)
  lexical_body <- clean_lexical_text(target_posts$selftext)
  title_unavailable <- stringi::stri_trans_tolower(title, locale = "en") %in%
    c(NA, "", "[removed]", "[deleted]")
  body_placeholder <- stringi::stri_trans_tolower(body, locale = "en")
  lost_title <- !has_post_text(lexical_title)
  lost_body <- !has_post_text(lexical_body)
  target_reason <- dplyr::case_when(
    title_unavailable ~ "title_unavailable",
    is.na(body) | body == "" ~ "body_empty",
    body_placeholder == "[removed]" ~ "body_removed",
    body_placeholder == "[deleted]" ~ "body_deleted",
    lost_title | lost_body ~ "no_text_after_markdown",
    TRUE ~ "eligible"
  )

  reason <- ifelse(in_window, "other_or_missing_flair", "outside_window")
  reason[target] <- target_reason
  markdown_empty_field <- rep(NA_character_, nrow(posts))
  markdown_empty_field[which(target)[target_reason == "no_text_after_markdown"]] <-
    ifelse(lost_title & lost_body, "both", ifelse(lost_title, "title", "body"))[
      target_reason == "no_text_after_markdown"
    ]
  posts_audit <- data.frame(
    id = posts$id, created_at_utc = utc_stamp(posts$created_utc), flair = posts$link_flair_text,
    raw_occurrences = occurrences, kept_raw_file = posts$raw_file, kept_raw_row = posts$raw_row,
    reason = reason, markdown_empty_field = markdown_empty_field
  )

  eligible <- target_reason == "eligible"
  frame <- target_posts[eligible, ]
  frame$sentiment_text <- join_post_text(title[eligible], body[eligible])
  frame$lexical_text <- join_post_text(lexical_title[eligible], lexical_body[eligible])
  frame <- frame[order(match(frame$link_flair_text, settings$flairs),
                       frame$created_utc, frame$id, method = "radix"), ]
  list(frame = frame, posts_audit = posts_audit, duplicate_audit = duplicate_audit)
}

sample_posts <- function(frame, settings) {
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  groups <- lapply(seq_along(settings$flairs), function(index) {
    group <- frame[frame$link_flair_text == settings$flairs[index], ]
    if (nrow(group) <= settings$max_posts_per_flair) return(group)
    set.seed(settings$sample_seed + index - 1L)
    selected <- sort(sample.int(nrow(group), settings$max_posts_per_flair, replace = FALSE))
    group[selected, ]
  })
  sample <- dplyr::bind_rows(groups)
  sample$sample_key <- sprintf("S%04d", seq_len(nrow(sample)))
  sample
}

preparation_counts <- function(rows, prepared, sample, settings) {
  audit <- prepared$posts_audit
  reason_levels <- c("title_unavailable", "body_empty", "body_removed", "body_deleted",
                     "no_text_after_markdown", "eligible")
  by_flair <- table(
    factor(audit$flair, levels = settings$flairs),
    factor(audit$reason, levels = reason_levels)
  )
  sampled <- table(factor(sample$link_flair_text, levels = settings$flairs))
  group_counts <- data.frame(
    flair = settings$flairs, target_posts = as.integer(rowSums(by_flair)),
    as.data.frame.matrix(by_flair), sampled_posts = as.integer(sampled),
    seed = settings$sample_seed + seq_along(settings$flairs) - 1L, row.names = NULL
  )
  flow_counts <- data.frame(
    step = c("raw_rows", "overlap_rows", "unique_posts", "outside_window", "within_window",
             "other_or_missing_flair", "target_flair", reason_levels, "sampled"),
    count = c(nrow(rows), nrow(rows) - nrow(audit), nrow(audit),
              sum(audit$reason == "outside_window"), sum(audit$reason != "outside_window"),
              sum(audit$reason == "other_or_missing_flair"), sum(by_flair),
              colSums(by_flair), nrow(sample)), row.names = NULL
  )
  stopifnot(nrow(prepared$frame) == sum(by_flair[, "eligible"]),
            sum(by_flair) == sum(audit$reason %in% reason_levels),
            sum(audit$raw_occurrences - 1L) == nrow(rows) - nrow(audit),
            !anyDuplicated(sample$id), !anyDuplicated(sample$sample_key),
            all(sample$id %in% prepared$frame$id),
            all(sample$link_flair_text %in% settings$flairs),
            all(sampled == pmin(by_flair[, "eligible"], settings$max_posts_per_flair)))
  list(group_counts = group_counts, flow_counts = flow_counts)
}

prepare_main <- function(args) {
  if (length(args) != 1L) stop("Usage: Rscript scripts/02_prepare.R run_YYYYMMDDTHHMMSSZ")
  run_dir <- collection_run_dir(args[1])
  manifest_path <- file.path(run_dir, "manifest.json")
  if (!file.exists(manifest_path)) stop("An audited, frozen collection is required: ", run_dir)
  run <- jsonlite::read_json(file.path(run_dir, "run.json"), simplifyVector = TRUE)
  stopifnot(identical(run$settings$subreddit, analysis$subreddit),
            run$settings$start == as.numeric(analysis$start_utc),
            run$settings$end == as.numeric(analysis$end_utc),
            identical(run$settings$flairs, analysis$flairs))
  archive <- audit_archive(run_dir, run$settings)
  verify_archive_manifest(run_dir, run, archive)

  prepared <- prepare_posts(archive$rows, analysis)
  sample <- sample_posts(prepared$frame, analysis)
  counts <- preparation_counts(archive$rows, prepared, sample, analysis)
  sample_ids <- data.frame(
    sample_key = sample$sample_key, id = sample$id, flair = sample$link_flair_text,
    created_at_utc = utc_stamp(sample$created_utc)
  )

  parent <- file.path("data", "private", "preparation")
  output <- file.path(parent, args[1])
  dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  already_frozen <- dir.exists(output)
  staging <- tempfile(".prepare-", tmpdir = if (already_frozen) tempdir() else parent)
  dir.create(staging)

  tables <- c(list(posts_audit = prepared$posts_audit, duplicate_audit = prepared$duplicate_audit,
                   sample_ids = sample_ids), counts)
  for (name in names(tables)) {
    readr::write_csv(tables[[name]], file.path(staging, paste0(name, ".csv")), na = "")
  }
  saveRDS(prepared$frame, file.path(staging, "sampling_frame.rds"), version = 3)
  saveRDS(sample, file.path(staging, "sample.rds"), version = 3)

  digests <- function(directory, files) {
    vapply(file.path(directory, files), file_sha256, character(1), USE.NAMES = FALSE)
  }
  files <- sort(list.files(staging), method = "radix")
  manifest <- list(
    method_version = "preparation-v1",
    source_run = args[1], source_manifest_sha256 = file_sha256(manifest_path),
    input_order = "UTC window, successful page, response row; first record per post ID",
    text_versions = list(sentiment = "whitespace-and-title-boundary-v1",
                         lexical = "commonmark-no-url-and-title-boundary-v1"),
    sample_cap = analysis$max_posts_per_flair, master_seed = analysis$sample_seed,
    rng = RNGkind(), group_counts = counts$group_counts, flow_counts = counts$flow_counts,
    r_version = as.character(getRversion()),
    package_versions = as.list(vapply(c("commonmark", "stringi", "dplyr", "readr"), function(package) {
      as.character(packageVersion(package))
    }, character(1))),
    files = data.frame(path = files, sha256 = digests(staging, files))
  )
  write_json_atomic(manifest, file.path(staging, "manifest.json"))

  if (!already_frozen && isTRUE(suppressWarnings(file.rename(staging, output)))) {
    message("Frozen sample: ", output)
  } else {
    files <- c(files, "manifest.json")
    stopifnot(identical(sort(list.files(output), method = "radix"),
                        sort(files, method = "radix")),
              identical(digests(staging, files), digests(output, files)))
    message("Frozen sample reproduced byte for byte: ", output)
  }
  print(counts$group_counts, row.names = FALSE)
}

if (sys.nframe() == 0L) prepare_main(commandArgs(trailingOnly = TRUE))

