# Create a blind pilot packet or evaluate a completed workbook against the locked protocol.
source("scripts/02_prepare.R")

annotation_root <- file.path("data", "private", "validation", "annotation-v1")
annotation_headers <- c("Annotation ID", "Title", "Body", "Sentiment", "Notes")

annotation_check_versions <- function() {
  for (package in c("sentimentr", "lexicon", "commonmark", "stringi")) {
    expected <- validation[[paste0(package, "_version")]]
    if (!identical(as.character(packageVersion(package)), expected)) {
      stop("Validation requires ", package, " ", expected, ".")
    }
  }
}

annotation_packet <- function(run_id) {
  collection_run_dir(run_id)
  annotation_check_versions()
  pilot_dir <- file.path("reddit_data_check", validation$pilot_run)
  pilot <- check_pilot(pilot_dir, analysis)
  prepared_dir <- file.path("data", "private", "preparation", run_id)
  prepared_manifest_path <- file.path(prepared_dir, "manifest.json")
  prepared <- jsonlite::read_json(prepared_manifest_path, simplifyVector = TRUE)
  stopifnot(identical(prepared$source_run, run_id))

  read_formal_ids <- function(filename) {
    path <- file.path(prepared_dir, filename)
    digest <- prepared$files$sha256[match(filename, prepared$files$path)]
    stopifnot(identical(file_sha256(path), digest))
    readRDS(path)$id
  }
  frame_ids <- read_formal_ids("sampling_frame.rds")
  sample_ids <- read_formal_ids("sample.rds")

  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  groups <- lapply(seq_along(analysis$flairs), function(index) {
    pool <- pilot[pilot$link_flair_text == analysis$flairs[index], ]
    pool <- pool[order(pool$created_utc, pool$id, method = "radix"), ]
    stopifnot(nrow(pool) >= validation$per_flair)
    set.seed(validation$split_seed + index - 1L)
    chosen <- pool[sample.int(nrow(pool), validation$per_flair), ]
    chosen$split <- rep(c("comparison", "holdout"), c(
      validation$comparison_per_flair, validation$per_flair - validation$comparison_per_flair
    ))
    chosen
  })
  selected <- dplyr::bind_rows(groups)
  set.seed(validation$blind_order_seed)
  selected <- selected[sample.int(nrow(selected)), ]
  ids <- sprintf("V%03d", seq_len(nrow(selected)))
  blind <- data.frame(annotation_id = ids, title = selected$title, body = selected$selftext)
  mapping <- data.frame(
    annotation_id = ids, post_id = selected$id, flair = selected$link_flair_text,
    created_at_utc = utc_stamp(selected$created_utc), split = selected$split,
    source = validation$pilot_run, in_formal_frame = selected$id %in% frame_ids,
    in_formal_sample = selected$id %in% sample_ids
  )
  stopifnot(!anyDuplicated(mapping$post_id), !anyDuplicated(ids),
            all(table(mapping$flair, mapping$split)[, "comparison"] == validation$comparison_per_flair),
            all(table(mapping$flair, mapping$split)[, "holdout"] ==
                validation$per_flair - validation$comparison_per_flair))

  parent <- dirname(annotation_root)
  dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  existing <- dir.exists(annotation_root)
  staging <- tempfile(".annotation-", tmpdir = if (existing) tempdir() else parent)
  dir.create(staging)
  readr::write_csv(mapping, file.path(staging, "internal_mapping.csv"))
  write_json_atomic(blind, file.path(staging, "blind_rows.json"))
  digest_paths <- function(dir, files) {
    as.list(setNames(vapply(file.path(dir, files), file_sha256, character(1), USE.NAMES = FALSE), files))
  }
  outputs <- c("internal_mapping.csv", "blind_rows.json")
  pilot_files <- c("request_log.csv", readr::read_csv(
    file.path(pilot_dir, "request_log.csv"), show_col_types = FALSE
  )$raw_file)
  protocol <- list(
    version = "annotation-v1", formal_run = run_id,
    formal_preparation_manifest_sha256 = file_sha256(prepared_manifest_path),
    settings = validation, flairs = analysis$flairs, rng = RNGkind(),
    locale_ctype = Sys.getlocale("LC_CTYPE"),
    protocol_sha256 = file_sha256("VALIDATION_PROTOCOL.md"),
    scoring_code_sha256 = file_sha256("scripts/03_validate.R"),
    text_preparation_code_sha256 = file_sha256("scripts/02_prepare.R"),
    pilot_files = digest_paths(pilot_dir, pilot_files),
    output_sha256 = digest_paths(staging, outputs)
  )
  write_json_atomic(protocol, file.path(staging, "protocol.json"))
  if (!existing && isTRUE(suppressWarnings(file.rename(staging, annotation_root)))) {
    message("Frozen annotation packet: ", annotation_root)
  } else {
    files <- c(outputs, "protocol.json")
    stopifnot(identical(digest_paths(staging, files), digest_paths(annotation_root, files)))
    message("Reproduced the frozen annotation packet byte for byte.")
  }
  print(table(mapping$flair, mapping$split))
  cat("Overlap with formal frame:", sum(mapping$in_formal_frame),
      "| formal sample:", sum(mapping$in_formal_sample), "\n")
}

annotation_inputs <- function() {
  protocol <- jsonlite::read_json(file.path(annotation_root, "protocol.json"), simplifyVector = TRUE)
  stopifnot(isTRUE(all.equal(protocol$settings, validation)),
            identical(protocol$locale_ctype, Sys.getlocale("LC_CTYPE")),
            identical(file_sha256("VALIDATION_PROTOCOL.md"), protocol$protocol_sha256),
            identical(file_sha256("scripts/03_validate.R"), protocol$scoring_code_sha256),
            identical(file_sha256("scripts/02_prepare.R"), protocol$text_preparation_code_sha256))
  for (file in names(protocol$output_sha256)) {
    stopifnot(identical(file_sha256(file.path(annotation_root, file)), protocol$output_sha256[[file]]))
  }
  list(
    protocol = protocol,
    blind = jsonlite::read_json(file.path(annotation_root, "blind_rows.json"), simplifyVector = TRUE),
    mapping = readr::read_csv(file.path(annotation_root, "internal_mapping.csv"), show_col_types = FALSE)
  )
}

check_annotation_labels <- function(workbook, blind) {
  sheet <- readxl::read_excel(workbook, sheet = "Labels", col_types = "text", trim_ws = FALSE,
                              .name_repair = "minimal")
  if (!identical(names(sheet), annotation_headers)) stop("Unexpected columns in the Labels sheet.")
  key <- sheet[["Annotation ID"]]
  label <- tolower(trimws(sheet[["Sentiment"]]))
  label[label %in% ""] <- NA_character_
  known <- key %in% blind$annotation_id
  position <- match(key, blind$annotation_id)
  duplicate <- duplicated(key) | duplicated(key, fromLast = TRUE)
  same_text <- function(actual, expected) {
    # Excel readers can normalize line endings in multiline cells.
    actual <- gsub("\r\n?", "\n", actual)
    expected <- gsub("\r\n?", "\n", expected)
    !is.na(actual) & !is.na(expected) & actual == expected
  }
  rows <- data.frame(
    annotation_id = key, human_label = label,
    text_matches = known & same_text(sheet[["Title"]], blind$title[position]) &
      same_text(sheet[["Body"]], blind$body[position]),
    reason = "ready"
  )
  rows$reason <- dplyr::case_when(
    !known ~ "unknown_id",
    duplicate ~ "duplicate_id",
    !rows$text_matches ~ "changed_source_text",
    is.na(label) ~ "label_missing",
    !label %in% validation$labels ~ "invalid_label",
    TRUE ~ "ready"
  )
  missing <- setdiff(blind$annotation_id, key)
  rows <- dplyr::bind_rows(rows, data.frame(
    annotation_id = missing, human_label = rep(NA_character_, length(missing)),
    text_matches = rep(FALSE, length(missing)), reason = rep("missing_id", length(missing))
  ))
  rows
}

score_annotation_posts <- function(posts, candidate) {
  stopifnot(candidate %in% c("A", "B"))
  transform_text <- if (candidate == "A") normalize_post_text else clean_lexical_text
  title <- transform_text(posts$title)
  body <- transform_text(posts$body)
  present <- has_post_text(title) & has_post_text(body)
  positions <- which(present)
  text <- join_post_text(title[present], body[present])
  output <- data.frame(annotation_id = posts$annotation_id, score = rep(NA_real_, nrow(posts)),
                       status = ifelse(present, "scoring_failed", "no_text"))

  if (length(text)) {
    sentences <- sentimentr::sentiment(
      sentimentr::get_sentences(text),
      polarity_dt = lexicon::hash_sentiment_jockers_rinker,
      valence_shifters_dt = lexicon::hash_valence_shifters
    )
    stopifnot(all(sentences$element_id %in% seq_along(text)))
    for (index in seq_along(text)) {
      rows <- sentences[sentences$element_id == index, ]
      position <- positions[index]
      counts <- rows$word_count
      valid <- !is.na(counts) & counts > 0
      if (nrow(rows) && !any(valid)) {
        output$status[position] <- "no_text"
      } else if (any(valid) && all(is.finite(rows$sentiment[valid]))) {
        output$score[position] <- mean(rows$sentiment[valid])
        output$status[position] <- "scored"
      }
    }
  }
  output$prediction <- dplyr::case_when(
    output$status != "scored" ~ "unscored",
    output$score < 0 ~ "negative",
    output$score > 0 ~ "positive",
    TRUE ~ "neutral"
  )
  output
}

annotation_metrics <- function(scored, labels) {
  actual <- labels$human_label[match(scored$annotation_id, labels$annotation_id)]
  stopifnot(all(actual %in% validation$labels))
  confusion <- table(
    human_label = factor(actual, levels = validation$labels),
    prediction = factor(scored$prediction, levels = c(validation$labels, "unscored"))
  )
  frequency <- rowSums(confusion)
  correct <- diag(confusion[, validation$labels, drop = FALSE])
  recall <- ifelse(frequency > 0, correct / frequency, NA_real_)
  list(
    confusion = as.data.frame(confusion),
    classes = data.frame(human_label = names(frequency), frequency = as.integer(frequency), recall = recall),
    overall = data.frame(n = length(actual), unscored = sum(scored$status != "scored"),
                         agreement = sum(correct) / length(actual),
                         mean_recall = if (all(frequency > 0)) mean(recall) else NA_real_)
  )
}

choose_annotation_candidate <- function(metrics_a, metrics_b) {
  scores <- c(metrics_a$overall$mean_recall, metrics_b$overall$mean_recall)
  minimum <- min(metrics_a$classes$frequency)
  if (anyNA(scores)) return(list(candidate = "A", low_confidence = TRUE,
                                reason = "human_class_absent", difference_b_minus_a = NA_real_))
  difference <- scores[2] - scores[1]
  tolerance <- 1e-12
  sensitivity <- 2 / (length(validation$labels) * minimum)
  reason <- c(if (minimum < 3L) "human_class_under_three",
              if (abs(difference) <= sensitivity + tolerance) "single_case_could_change_ranking")
  list(candidate = if (difference > tolerance) "B" else "A",
       low_confidence = length(reason) > 0L, reason = reason, difference_b_minus_a = difference)
}

evaluate_annotation <- function(workbook) {
  output <- file.path(annotation_root, "evaluation-v1")
  if (dir.exists(output)) stop("The holdout evaluation is already frozen: ", output)
  annotation_check_versions()
  inputs <- annotation_inputs()
  check <- check_annotation_labels(workbook, inputs$blind)
  readr::write_csv(check, file.path(annotation_root, "label_check.csv"), na = "")
  print(table(check$reason))
  if (!all(check$reason == "ready")) stop("Correct the rows identified in label_check.csv.")

  comparison_ids <- inputs$mapping$annotation_id[inputs$mapping$split == "comparison"]
  comparison <- inputs$blind[inputs$blind$annotation_id %in% comparison_ids, ]
  score_a <- score_annotation_posts(comparison, "A")
  score_b <- score_annotation_posts(comparison, "B")
  metrics_a <- annotation_metrics(score_a, check)
  metrics_b <- annotation_metrics(score_b, check)
  decision <- choose_annotation_candidate(metrics_a, metrics_b)

  holdout_ids <- inputs$mapping$annotation_id[inputs$mapping$split == "holdout"]
  holdout <- inputs$blind[inputs$blind$annotation_id %in% holdout_ids, ]
  score_h <- score_annotation_posts(holdout, decision$candidate)
  metrics_h <- annotation_metrics(score_h, check)
  staging <- tempfile(".evaluation-", tmpdir = annotation_root)
  dir.create(staging)
  metrics <- list(comparison_A = metrics_a, comparison_B = metrics_b, holdout = metrics_h)
  for (set in names(metrics)) {
    for (metric in names(metrics[[set]])) {
      readr::write_csv(metrics[[set]][[metric]], file.path(staging, paste0(set, "_", metric, ".csv")), na = "")
    }
  }
  predictions <- dplyr::bind_rows(
    transform(score_a, analysis_set = "comparison", candidate = "A"),
    transform(score_b, analysis_set = "comparison", candidate = "B"),
    transform(score_h, analysis_set = "holdout", candidate = decision$candidate)
  )
  predictions$human_label <- check$human_label[match(predictions$annotation_id, check$annotation_id)]
  readr::write_csv(predictions, file.path(staging, "prediction_audit.csv"), na = "")
  write_json_atomic(list(decision = decision, form_sha256 = file_sha256(workbook),
                         protocol_sha256 = file_sha256(file.path(annotation_root, "protocol.json"))),
                    file.path(staging, "selection.json"))
  if (!file.rename(staging, output)) stop("Could not freeze evaluation: ", output)
  message("Frozen comparison and one-time holdout: ", output)
}

validation_main <- function(args) {
  if (length(args) != 2L || !args[1] %in% c("packet", "evaluate")) {
    stop("Usage: Rscript scripts/03_validate.R packet RUN_ID | evaluate FILLED_WORKBOOK.xlsx")
  }
  if (args[1] == "packet") annotation_packet(args[2]) else evaluate_annotation(args[2])
}

if (sys.nframe() == 0L) validation_main(commandArgs(trailingOnly = TRUE))

