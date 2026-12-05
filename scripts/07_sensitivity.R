# Optional raw-text analysis. Supply the prepared sample as the first argument.
args <- commandArgs(TRUE)
p <- readRDS(if(length(args)) args[1] else "data/private/preparation/run_20261201T023120Z/sample.rds")
s <- sentimentr::get_sentences(p$sentiment_text)
words <- c("debt","mortgage","savings","emergency")
score <- function(ignore) {
  dict <- data.table::copy(lexicon::hash_sentiment_jockers_rinker)
  stopifnot(all(ignore %in% dict$x))
  dict$y[dict$x %in% ignore] <- 0
  z <- sentimentr::sentiment(s, polarity_dt=dict, valence_shifters_dt=lexicon::hash_valence_shifters)
  m <- aggregate(sentiment ~ element_id, subset(z,word_count>0), mean)
  m$sentiment[match(seq_len(nrow(p)),m$element_id)]
}
cases <- c(list(original=character()),setNames(as.list(words),words),list(four=words,expanded=c(words,"credit","money","interest")))
out <- data.frame(flair=p$link_flair_text,sapply(cases,score))
ref <- read.csv("data/report/post_scores.csv")
stopifnot(identical(out$flair,ref$flair),max(abs(out$original-ref$score))<1e-10,max(abs(out$four-ref$rescored))<1e-10)
write.csv(out,"data/report/sensitivity.csv",row.names=FALSE)
print(aggregate(.~flair,out,mean))
