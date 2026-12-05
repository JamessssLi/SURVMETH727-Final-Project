# Rebuild the public word totals from the frozen formal sample.
if (dir.exists(".R-library")) .libPaths(c(".R-library", .libPaths()))
source("scripts/01_collect.R")
stopifnot(as.character(packageVersion("sentimentr")) == validation$sentimentr_version,
          as.character(packageVersion("lexicon")) == validation$lexicon_version)
prepared <- file.path("data/private/preparation", "run_20261201T023120Z")
sample_file <- file.path(prepared, "sample.rds")
manifest <- jsonlite::read_json(file.path(prepared, "manifest.json"), simplifyVector = TRUE)
stopifnot(file_sha256(sample_file) ==
            manifest$files$sha256[manifest$files$path == "sample.rds"])
posts <- readRDS(sample_file)
drivers <- lapply(analysis$flairs, function(flair) {
  sentences <- sentimentr::get_sentences(posts$sentiment_text[posts$link_flair_text == flair])
  matched <- sentimentr::extract_sentiment_terms(sentences,
    polarity_dt = lexicon::hash_sentiment_jockers_rinker)
  counts <- as.data.frame(attr(matched, "counts"))
  counts <- counts[counts$polarity != 0, ]
  counts$total <- counts$polarity * counts$n
  ranked <- counts[order(-abs(counts$total), counts$words, method = "radix"), ]
  top <- rbind(head(ranked[ranked$total < 0, ], 5), head(ranked[ranked$total > 0, ], 5))
  data.frame(flair = flair, word = top$words, polarity = top$polarity,
             occurrences = top$n, total = top$total)
})
readr::write_csv(do.call(rbind, drivers), "data/report/driver_words.csv")
