library(ggplot2)

flairs <- c("Debt", "Housing", "Saving")
palette_flair <- c(Debt = "#A95334", Housing = "#38698A", Saving = "#15766B")
source_line <- "Source: Arctic Shift, r/personalfinance, January 2026"
report_input <- function(name) read.csv(file.path("data", "report", paste0(name, ".csv")))
pdf_engine <- if (Sys.info()[["sysname"]] == "Darwin" && !file.exists("/opt/X11/lib/libXrender.1.dylib")) {
  "quartz_pdf"
} else "cairo_pdf"

plot_style <- function(size) {
  theme_minimal(base_size = size) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
          axis.title.y = element_blank(), axis.text = element_text(colour = "#293C44"),
          legend.position = "none", strip.text = element_text(face = "bold"),
          plot.margin = margin(3, 7, 2, 4))
}

# Independent simple random samples without replacement within each frozen flair.
# column = "rescored" uses scores with debt, mortgage, savings and emergency set to zero.
score_inference <- function(column = "score") {
  posts <- report_input("post_scores")
  frame <- report_input("group_counts")
  groups <- do.call(rbind, lapply(split(posts[[column]], posts$flair), function(x)
    data.frame(n = length(x), mean = mean(x), s2 = var(x))))
  groups$flair <- rownames(groups)
  N <- frame$eligible[match(groups$flair, frame$flair)]
  groups$v <- (1 - groups$n / N) * groups$s2 / groups$n
  radius <- qt(.975, groups$n - 1) * sqrt(groups$v)
  groups$lower <- groups$mean - radius
  groups$upper <- groups$mean + radius
  pairs <- combn(nrow(groups), 2, simplify = FALSE)
  differences <- do.call(rbind, lapply(pairs, function(i) {
    v <- groups$v[i]
    se <- sqrt(sum(v))
    df <- sum(v)^2 / sum(v^2 / (groups$n[i] - 1))
    gap <- diff(groups$mean[i])
    radius <- qt(1 - .05 / (2 * length(pairs)), df) * se
    data.frame(first = groups$flair[i[2]], second = groups$flair[i[1]], gap = gap,
               lower = gap - radius, upper = gap + radius,
               adjusted_p = min(1, 2 * length(pairs) * pt(-abs(gap / se), df)))
  }))
  list(groups = groups, differences = differences)
}

score_plot <- function(size = 12) {
  x <- report_input("post_scores")
  x$row <- match(x$flair, rev(flairs))
  counts <- table(factor(x$flair, levels = rev(flairs)))
  means <- score_inference()$groups
  means$row <- match(means$flair, rev(flairs)) + .29
  ggplot(x, aes(score, row)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "#606C71", linewidth = .45) +
    geom_point(aes(colour = flair), size = 1.25, alpha = .32,
               position = position_jitter(width = 0, height = .18, seed = 727)) +
    geom_boxplot(aes(group = flair, colour = flair), orientation = "y", width = .20,
                 fill = "white", alpha = .74, outlier.shape = NA, linewidth = .55) +
    geom_errorbar(data = means, aes(y = row, xmin = lower, xmax = upper), orientation = "y",
                  inherit.aes = FALSE, width = .13, linewidth = .62, colour = "#102C36") +
    geom_point(data = means, aes(mean, row), inherit.aes = FALSE, shape = 18,
               colour = "#102C36", size = 2.2) +
    scale_y_continuous(breaks = 1:3, labels = paste0(names(counts), "\n(n = ",counts,")"),
                       limits = c(.58,3.51)) +
    scale_x_continuous(breaks = seq(-.4,.6,.2), limits = c(-.45,.6)) +
    scale_colour_manual(values = palette_flair) +
    labs(x = "Post-level sentimentr score") + plot_style(size)
}

terms_plot <- function(size = 11) {
  x <- report_input("tfidf_display")
  x$flair <- factor(x$flair, levels = flairs)
  x$term <- factor(paste(x$flair, x$word), levels = rev(paste(x$flair, x$word)))
  ggplot(x, aes(mean_tfidf, term, fill = flair)) +
    geom_col(width = .65) + facet_wrap(~flair, nrow = 1, scales = "free_y") +
    scale_y_discrete(labels = function(s) sub("^[^ ]+ ", "", s)) +
    scale_x_continuous(limits = c(0, max(x$mean_tfidf) * 1.04),
                       breaks = seq(0, max(x$mean_tfidf) * 1.04, .02),
                       expand = expansion(mult = c(0,.01))) +
    scale_fill_manual(values = palette_flair) +
    labs(x = "Mean post-level TF-IDF within flair") + plot_style(size)
}

driver_plot <- function(size = 10) {
  x <- report_input("driver_words")
  x$flair <- factor(x$flair, flairs)
  x <- x[order(x$flair, -x$total), ]
  x$term <- factor(paste(x$flair, x$word), levels = rev(paste(x$flair, x$word)))
  ggplot(x, aes(total, term, fill = total > 0)) +
    facet_wrap(~flair, nrow = 1, scales = "free_y") +
    geom_col(width = .72) + geom_vline(xintercept = 0, colour = "#273B40", linewidth = .35) +
    scale_fill_manual(values = c("FALSE" = "#A24E39", "TRUE" = "#197567")) +
    scale_y_discrete(labels = function(s) sub("^[^ ]+ ", "", s)) +
    scale_x_continuous(limits = c(-300, 150), breaks = c(-250, 0, 100)) +
    labs(x = "Dictionary polarity × occurrences") + plot_style(size)
}

flow_plot <- function() {
  f <- report_input("flow_counts")
  n <- setNames(f$count, f$step)
  g <- report_input("group_counts")
  d <- data.frame(x = 1:4, label = c("Archive", "Target flairs", "Eligible", "Sampled"),
                  count = format(n[c("unique_posts","target_flair","eligible","sampled")],
                                 trim = TRUE, big.mark = ","),
                  detail = c("All flairs", paste(g$target_posts, collapse=" / "),
                             paste(g$eligible, collapse=" / "), paste(g$sampled_posts, collapse=" / ")))
  ggplot(d, aes(x, 0)) +
    geom_rect(aes(xmin=x-.42, xmax=x+.42, ymin=-.44, ymax=.44), fill="#EFF4F3", colour=NA) +
    geom_segment(data=d[1:3,], aes(x=x+.425, xend=x+.565, y=0, yend=0),
                 arrow=grid::arrow(length=grid::unit(.065,"inches"),type="closed"),
                 linewidth=.48, colour="#356D68") +
    geom_text(aes(y=.24,label=label),size=3.5,colour="#294451") +
    geom_text(aes(y=-.01,label=count),size=5.2,fontface="bold",colour="#18665F") +
    geom_text(aes(y=-.28,label=detail),size=3.1,colour="#294451") +
    scale_x_continuous(expand=expansion(add=.015)) +
    scale_y_continuous(expand=expansion(mult=.04)) + theme_void()
}

if (sys.nframe() == 0L) {
  dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
  device <- if (pdf_engine == "quartz_pdf") {
    function(filename, width, height, ...) grDevices::quartz(type="pdf", file=filename,
                                                             width=width, height=height)
  } else grDevices::cairo_pdf
  save_plot <- function(name, plot, height) {
    ggsave(file.path("outputs/figures", paste0(name, ".pdf")),
           plot + labs(caption=source_line) + theme(plot.caption=element_text(size=8, hjust=0)),
           device=device, width=7, height=height)
  }
  save_plot("sentiment", score_plot(), 3.1)
  save_plot("tfidf", terms_plot(), 2.6)
  save_plot("driver-words", driver_plot(), 3.35)
  save_plot("sample-flow", flow_plot() + labs(subtitle="Group counts in Debt / Housing / Saving order"), 1.45)
}

change_plot <- function(size=14) {
  a <- score_inference()$groups
  b <- score_inference("rescored")$groups
  x <- data.frame(topic=factor(a$flair,levels=rev(flairs)),before=a$mean,after=b$mean)
  ggplot(x,aes(y=topic)) +
    geom_segment(aes(x=before,xend=after,yend=topic),colour="#A5B5BB",linewidth=1.5) +
    geom_point(aes(x=before),shape=21,fill="white",colour="#17435A",size=4,stroke=1.25) +
    geom_point(aes(x=after),shape=17,colour="#A94116",size=4.3) +
    geom_text(aes(x=before,label=sprintf("%.3f",before)),nudge_y=.25,colour="#17435A",size=size*.31,fontface="bold") +
    geom_text(aes(x=after,label=sprintf("%.3f",after)),nudge_y=-.25,colour="#A94116",size=size*.31,fontface="bold") +
    scale_x_continuous(limits=c(0,.14),breaks=seq(0,.14,.02)) +
    scale_y_discrete(expand=expansion(add=.53)) +
    labs(x="Mean sentiment score") + plot_style(size) +
    theme(axis.text.y=element_text(face="bold",size=size),axis.title.x=element_text(size=size*.85))
}
