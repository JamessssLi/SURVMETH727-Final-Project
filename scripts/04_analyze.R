# Run from the project root. All outputs are derived from the selected validation run.
source("scripts/03_validate.R")

lexical_counts <- function(text, keys) {
  # Remove contact details and links before separating words.
  text <- stringi::stri_trans_tolower(text, locale = "en")
  text <- stringi::stri_replace_all_regex(text, "[\\u2018\\u2019]", "'")
  remove <- paste(c(
    "[\\w.%+_-]+@[\\w.-]+\\.[a-z]{2,}",
    "(?:https?://|www\\.)\\S+",
    "\\b(?:[a-z0-9-]+\\.)+[a-z]{2,}(?:/\\S*)?",
    "(?<!\\w)(?:/?[ur]/|@)[\\w-]+",
    "&(?:[a-z]+|#\\w+);"
  ), collapse = "|")
  text <- stringi::stri_replace_all_regex(text, remove, " ")
  words <- stringi::stri_extract_all_regex(text, "[\\p{L}\\p{N}_]+(?:'[\\p{L}]+)*",
                                           omit_no_match = TRUE)
  tokens <- data.frame(sample_key = rep(keys, lengths(words)), word = unlist(words, use.names = FALSE))
  # Retain words and conventional retirement-plan names; exclude free-form alphanumeric IDs.
  retain <- stringi::stri_detect_regex(tokens$word, "^\\p{L}{2,}(?:'\\p{L}+)*$") |
    tokens$word %in% c("401k", "403b", "457b")
  tokens <- tokens[retain & !tokens$word %in% tidytext::stop_words$word, ]
  dplyr::count(tokens, sample_key, word, name = "n")
}

post_tfidf <- function(counts, documents, min_coverage) {
  document_totals <- dplyr::summarise(dplyr::group_by(counts, sample_key), token_n = sum(n),
                                      .groups = "drop")
  docs <- dplyr::left_join(documents, document_totals, by = "sample_key")
  docs$token_n[is.na(docs$token_n)] <- 0L
  denominators <- dplyr::summarise(dplyr::group_by(docs, flair), sampled = dplyr::n(),
    lexical_documents = sum(token_n > 0), empty_documents = sum(token_n == 0), .groups = "drop")
  weights <- tidytext::bind_tf_idf(counts, word, sample_key, n)
  weights <- dplyr::left_join(weights, documents, by = "sample_key")
  ranks <- dplyr::summarise(dplyr::group_by(weights, flair, word),
    coverage = dplyr::n(), total_weight = sum(tf_idf), .groups = "drop")
  ranks <- dplyr::left_join(ranks[ranks$coverage >= min_coverage, ], denominators, by = "flair")
  ranks$mean_tfidf <- ranks$total_weight / ranks$lexical_documents
  ranks <- ranks[order(ranks$flair, -ranks$mean_tfidf, ranks$word, method = "radix"), ]
  ranks <- dplyr::mutate(dplyr::group_by(ranks, flair), rank = dplyr::row_number()) |>
    dplyr::ungroup()
  list(documents = docs, denominators = denominators, weights = weights, ranking = ranks)
}

summarize_scores <- function(posts) {
  values <- posts$score[posts$status == "scored"]
  q <- if (length(values)) as.numeric(quantile(values, c(0,.25,.5,.75,1))) else rep(NA_real_, 5)
  spread <- q[4] - q[2]
  extreme <- values < q[2] - 1.5 * spread | values > q[4] + 1.5 * spread
  data.frame(flair = posts$flair[1], sampled = nrow(posts), scored = length(values),
    no_text = sum(posts$status == "no_text"), failed = sum(posts$status == "scoring_failed"),
    zero_scores = sum(values == 0), mean = if (length(values)) mean(values) else NA_real_,
    min = q[1], q1 = q[2], median = q[3], q3 = q[4], max = q[5],
    tukey_outliers = sum(extreme),
    mean_inside_fences = if (any(!extreme)) mean(values[!extreme]) else NA_real_,
    median_post_words = median(posts$post_words))
}

analyze_main <- function() {
  annotation_check_versions()
  inputs <- annotation_inputs()
  evaluation <- file.path(annotation_root, "evaluation-v1")
  decision_path <- file.path(evaluation, "selection.json")
  decision <- jsonlite::read_json(decision_path, simplifyVector = TRUE)
  stopifnot(identical(decision$protocol_sha256, file_sha256(file.path(annotation_root, "protocol.json"))),
            identical(decision$form_sha256, file_sha256(file.path(annotation_root, "intake",
                                                                  "Validated_Sentiment_Labels.xlsx"))))
  candidate <- decision$decision$candidate
  run <- inputs$protocol$formal_run
  prepared <- file.path("data/private/preparation", run)
  source_file <- file.path(prepared, "manifest.json")
  stopifnot(identical(file_sha256(source_file), inputs$protocol$formal_preparation_manifest_sha256))
  manifest <- jsonlite::read_json(source_file, simplifyVector = TRUE)
  sample_path <- file.path(prepared, "sample.rds")
  stopifnot(identical(file_sha256(sample_path), manifest$files$sha256[manifest$files$path == "sample.rds"]))
  sample <- readRDS(sample_path)
  docs <- data.frame(sample_key = sample$sample_key, flair = sample$link_flair_text)
  stopifnot(!anyDuplicated(sample$id), !anyDuplicated(docs$sample_key),
            all(table(factor(docs$flair, levels = manifest$group_counts$flair)) ==
                  manifest$group_counts$sampled_posts))
  scored <- score_annotation_posts(data.frame(annotation_id = sample$sample_key,
                                  title = sample$title, body = sample$selftext), candidate)
  stopifnot(identical(docs$sample_key, scored$annotation_id),
            all(is.finite(scored$score) == (scored$status == "scored")))
  scores <- data.frame(docs, score = scored$score, status = scored$status,
                       post_words = stringi::stri_count_words(sample$sentiment_text))
  summary <- dplyr::bind_rows(lapply(split(scores, factor(scores$flair, levels = analysis$flairs)),
                                    summarize_scores))
  pair <- combn(seq_len(nrow(summary)), 2)
  contrasts <- data.frame(first = summary$flair[pair[2,]], second = summary$flair[pair[1,]],
                          mean_first_minus_second = summary$mean[pair[2,]] - summary$mean[pair[1,]])
  counts <- lexical_counts(sample$lexical_text, docs$sample_key)
  vocab <- post_tfidf(counts, docs, min_coverage = lexical_settings$min_documents_per_flair)
  top <- vocab$ranking[vocab$ranking$rank <= lexical_settings$display_terms, ]
  validation_summary <- dplyr::bind_rows(lapply(c("comparison_A","comparison_B","holdout"), function(set) {
    data.frame(set = set, readr::read_csv(file.path(evaluation, paste0(set, "_overall.csv")),
                                          show_col_types = FALSE))
  }))
  tables <- list(post_scores = scores, sentiment_summary = summary, mean_differences = contrasts,
                 lexical_documents = vocab$documents, lexical_counts = vocab$denominators,
                 tfidf_ranking = vocab$ranking, tfidf_display = top, validation_summary = validation_summary)
  parent <- "data/private/analysis"
  output <- file.path(parent, run)
  dir.create(parent, recursive = TRUE, showWarnings = FALSE)
  staging <- tempfile(".analysis-", tmpdir = if (dir.exists(output)) tempdir() else parent)
  dir.create(staging)
  for (name in names(tables)) readr::write_csv(tables[[name]], file.path(staging, paste0(name, ".csv")), na = "")
  saveRDS(vocab$weights, file.path(staging, "post_tfidf.rds"), version = 3)
  files <- sort(list.files(staging), method = "radix")
  write_json_atomic(list(run = run, source_manifest_sha256 = file_sha256(source_file),
    sample_sha256 = file_sha256(sample_path), selection_sha256 = file_sha256(decision_path),
    candidate = candidate, low_confidence = decision$decision$low_confidence,
    sentimentr = as.character(packageVersion("sentimentr")), lexicon = as.character(packageVersion("lexicon")),
    aggregation = "Arithmetic mean of sentence scores with positive word count; validation scoring function",
    lexical_settings = lexical_settings, stopwords = "tidytext::stop_words",
    tidytext = as.character(packageVersion("tidytext")),
    corpus = "All nonempty lexical documents across flairs; natural log IDF",
    group_mean = "Sum of post-level weights divided by all nonempty lexical documents in the flair",
    files = data.frame(path = files, sha256 = vapply(file.path(staging, files), file_sha256,
                                                      character(1), USE.NAMES = FALSE))),
    file.path(staging, "manifest.json"))
  if (dir.exists(output)) {
    files <- c(files, "manifest.json")
    stopifnot(all(vapply(files, function(file) {
      identical(file_sha256(file.path(staging, file)), file_sha256(file.path(output, file)))
    }, logical(1))))
    message("Reproduced frozen analysis.")
  } else if (!file.rename(staging, output)) stop("Could not publish analysis: ", output)
  print(summary, row.names = FALSE)
  print(contrasts, row.names = FALSE)
  print(vocab$denominators)
  print(top[, c("flair", "word", "rank", "coverage", "mean_tfidf")], n = Inf)
}

if (sys.nframe() == 0L) analyze_main()

