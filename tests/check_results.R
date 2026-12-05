source("scripts/05_figures.R")
x <- report_input("post_scores")
z <- report_input("sensitivity")
v <- report_input("validation_rows")
a <- score_inference()$differences
b <- score_inference("rescored")$differences
stopifnot(all(table(x$flair)==200),nrow(x)==600,identical(z$flair,x$flair),
 max(abs(z$original-x$score))<1e-10,max(abs(z$four-x$rescored))<1e-10,
 all(a$adjusted_p<.001),round(b$adjusted_p[1],2)==.31,all(b$adjusted_p[-1]<.001),
 all(round(100*(1-b$gap/a$gap))==c(71,46,20)))
for (g in split(subset(v,analysis_set=="comparison"),subset(v,analysis_set=="comparison")$candidate)) {
  hit <- g$human_label==g$prediction
  stopifnot(length(hit)==39,sum(hit)==6,abs(mean(tapply(hit,g$human_label,mean))-2/9)<1e-9)
}
h <- subset(v,analysis_set=="holdout")
stopifnot(nrow(h)==15,sum(h$human_label==h$prediction)==2,
 sum(h$human_label=="neutral")==11,sum(h$human_label=="neutral" & h$prediction=="positive")==9)
print(aggregate(.~flair,z,mean))
print(a)
print(b)
print(table(h$human_label,h$prediction))
