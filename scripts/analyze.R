# Recalculate the numeric results from the sample made by collect.R.
library(dplyr)
p <- readRDS("private/sample.rds")
save_table <- function(x, name) write.csv(x, file.path("private", paste0(name, ".csv")), row.names = FALSE)

sentences <- sentimentr::get_sentences(p$sentiment)
words <- c("debt", "mortgage", "savings", "emergency")
score <- function(ignore) {
  dict <- data.table::copy(lexicon::hash_sentiment_jockers_rinker)
  stopifnot(all(ignore %in% dict$x))
  dict$y[dict$x %in% ignore] <- 0
  z <- sentimentr::sentiment(sentences, polarity_dt = dict,
                             valence_shifters_dt = lexicon::hash_valence_shifters)
  m <- aggregate(sentiment ~ element_id, subset(z, word_count > 0), mean)
  m$sentiment[match(seq_len(nrow(p)), m$element_id)]
}
cases <- c(list(original = character()), setNames(as.list(words), words),
           list(four = words, expanded = c(words, "credit", "money", "interest")))
out <- data.frame(flair = p$flair, sapply(cases, score))
stopifnot(!anyNA(out))
save_table(out, "scores")

# Rank raw dictionary totals before the sentence adjustments.
totals <- lapply(unique(p$flair), function(topic) {
  sentences <- sentimentr::get_sentences(p$sentiment[p$flair == topic])
  hits <- sentimentr::extract_sentiment_terms(sentences,
    polarity_dt = lexicon::hash_sentiment_jockers_rinker)
  as.data.frame(attr(hits, "counts")) |>
    filter(polarity != 0) |>
    transmute(flair = topic, word = words, polarity, occurrences = n, total = n * polarity) |>
    group_by(positive = total > 0) |>
    slice_max(abs(total), n = 5, with_ties = FALSE) |>
    ungroup() |> select(-positive)
})
save_table(bind_rows(totals), "driver_words")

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

# Restrict normalization to listed financial nouns and account abbreviations.
singular <- c(loans="loan", cards="card", debts="debt", payments="payment", balances="balance",
  accounts="account", banks="bank", mortgages="mortgage", houses="house", homes="home",
  apartments="apartment", cars="car", funds="fund", deposits="deposit", rates="rate",
  properties="property", jobs="job", months="month", students="student",
  hysas="hysa", hsas="hsa", iras="ira", helocs="heloc")
counts <- lexical_counts(p$vocabulary, seq_len(nrow(p)))
index <- match(counts$word, names(singular))
counts$word[!is.na(index)] <- unname(singular[index[!is.na(index)]])
# Divide by all posts in the topic, including posts where the term was absent.
sizes <- table(p$flair)
terms <- counts |>
  group_by(sample_key, word) |>
  summarise(n = sum(n), .groups = "drop") |>
  tidytext::bind_tf_idf(word, sample_key, n) |>
  mutate(flair = p$flair[sample_key]) |>
  group_by(flair, word) |>
  summarise(coverage = n(), mean_tfidf = sum(tf_idf) / as.numeric(sizes[first(flair)]),
            .groups = "drop") |>
  filter(coverage >= 3) |>
  arrange(flair, desc(mean_tfidf), word) |>
  group_by(flair) |> slice_head(n = 6) |> mutate(rank = row_number()) |> ungroup()
save_table(terms, "tfidf_display")
