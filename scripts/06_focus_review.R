# Rebuild the pooled TF-IDF ranking and the four-word rescoring on the frozen formal sample.
source("scripts/04_analyze.R")
annotation_check_versions()
run <- "run_20261201T023120Z"
prepared <- file.path("data/private/preparation", run)
original <- file.path("data/private/analysis", run)
audit <- file.path("data/private/focus-review", run)
dir.create(audit, recursive = TRUE, showWarnings = FALSE)
sample_file <- file.path(prepared, "sample.rds")
manifest <- jsonlite::read_json(file.path(prepared, "manifest.json"), simplifyVector = TRUE)
stopifnot(file_sha256(sample_file) == manifest$files$sha256[manifest$files$path == "sample.rds"])
posts <- readRDS(sample_file)
docs <- data.frame(sample_key = posts$sample_key, flair = posts$link_flair_text)

# Restrict normalization to listed financial nouns and account abbreviations.
singular <- c(loans="loan", cards="card", debts="debt", payments="payment", balances="balance",
  accounts="account", banks="bank", mortgages="mortgage", houses="house", homes="home",
  apartments="apartment", cars="car", funds="fund", deposits="deposit", rates="rate",
  properties="property", jobs="job", months="month", students="student",
  hysas="hysa", hsas="hsa", iras="ira", helocs="heloc")
counts <- lexical_counts(posts$lexical_text, docs$sample_key)
index <- match(counts$word, names(singular))
counts$word[!is.na(index)] <- unname(singular[index[!is.na(index)]])
counts <- dplyr::summarise(dplyr::group_by(counts, sample_key, word), n=sum(n), .groups="drop")
ranks <- post_tfidf(counts, docs, lexical_settings$min_documents_per_flair)$ranking
display <- subset(ranks, rank <= lexical_settings$display_terms,
                  select=c(flair, word, coverage, mean_tfidf, rank))

# Exact entries only. Preserve all text, phrase matching, sentence boundaries and aggregation.
target <- c("debt","mortgage","savings","emergency")
lex <- data.table::copy(lexicon::hash_sentiment_jockers_rinker)
i <- match(target, lex$x)
stopifnot(!anyNA(i), all(lex$y[i] != 0))
lex$y[i] <- 0
input <- data.frame(annotation_id=docs$sample_key, title=posts$title, body=posts$selftext)
baseline <- score_annotation_posts(input, "A")
sentences <- sentimentr::get_sentences(posts$sentiment_text)
rescored <- sentimentr::sentiment(sentences, polarity_dt=lex,
                                  valence_shifters_dt=lexicon::hash_valence_shifters)
means_by_post <- aggregate(sentiment ~ element_id, subset(rescored, word_count > 0), mean,
                           na.action=na.fail)
neutralized <- means_by_post$sentiment[match(seq_len(nrow(posts)), means_by_post$element_id)]
frozen <- read.csv(file.path(original, "post_scores.csv"))
stopifnot(identical(baseline$annotation_id, frozen$sample_key),
          identical(docs$flair, frozen$flair), all(is.finite(neutralized)),
          max(abs(baseline$score - frozen$score)) < 1e-12)
paired <- data.frame(docs, original=baseline$score, neutralized=neutralized)
means <- aggregate(cbind(original, neutralized) ~ flair, paired, mean)
readr::write_csv(paired, file.path(audit,"paired_scores.csv"))
readr::write_csv(means, file.path(audit,"group_means.csv"))
readr::write_csv(data.frame(flair=paired$flair, score=paired$original, rescored=paired$neutralized),
                 "data/report/post_scores.csv")
readr::write_csv(display, "data/report/tfidf_display.csv")
print(means)
print(display, n=18)
