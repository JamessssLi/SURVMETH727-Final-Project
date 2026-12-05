# Debt, Housing, and Saving

Yuxuan Li · SURVMETH 727 · Fall 2026

How much do ordinary financial words affect sentiment scores? In 600 January 2026 posts from Reddit's r/personalfinance, the average Saving score exceeded the Debt score by 0.086. Giving four terms zero weight reduced the gap to 0.046. Changing *debt* alone produced almost the entire increase in the Debt mean.

## Reproduce the paper and slides

Download or clone this repository. Open R in the repository root. Install Pandoc and a LaTeX distribution with Beamer, booktabs and Latin Modern. RStudio includes Pandoc. TinyTeX is a convenient LaTeX option.

```r
install.packages(c("rmarkdown", "knitr", "ggplot2"))
# If you need LaTeX, run the following two lines once.
# install.packages("tinytex")
# tinytex::install_tinytex()
source("build.R")
source("tests/check_results.R")
```

The build writes **outputs/report.pdf** and **outputs/presentation.pdf**. You can also knit [report.Rmd](report.Rmd) or [presentation.Rmd](presentation.Rmd) separately. All inputs needed to render both documents are in [data/report](data/report). Rendering works offline once dependencies are installed.

The check prints group means, pairwise comparisons and the human review counts. Tested with R 4.5.3, rmarkdown 2.31, knitr 1.51, ggplot2 4.0.3, Pandoc 3.9.0.2 and TeX Live 2026.

## Read the data

| CSV | Contents |
|---|---|
| flow_counts, group_counts | Archive, exclusions, sampling frames and seeds |
| post_scores, sentiment_summary | One pair of scores per post and descriptive statistics by topic |
| sensitivity | Same rows, with each word changed separately, all four together, or seven together |
| tfidf_display, driver_words | Leading TF-IDF terms and raw dictionary weight totals |
| validation_rows | Scores and human labels. The same 39 comparison posts appear under A and B. The 15 held-out posts appear once under A. |
| validation_summary, holdout_confusion | Agreement and held-out classification counts |

[05_figures.R](scripts/05_figures.R) computes the comparisons and draws the figures. It uses the eligible count for each topic in the finite population correction. Each set of three pairwise tests uses a Bonferroni adjustment. Individual group intervals in Figure 2 are pointwise.

## How the inputs were made

The [Arctic Shift API](https://github.com/ArthurHeitmann/arctic_shift/blob/master/api/README.md) supplied January 2026 posts. The repository omits Reddit text, identifiers and the original annotation workbook. The included numeric data reproduce the reported comparisons without redistributing personal finance posts.

For a fresh collection, install httr2, jsonlite, dplyr, readr, openssl, commonmark and stringi. From the project root run the following in a shell, choosing a new run ID for each collection.

```sh
Rscript scripts/01_collect.R collect run_20261205T120000Z
Rscript scripts/01_collect.R audit run_20261205T120000Z
Rscript scripts/02_prepare.R run_20261205T120000Z
```

The archive can change. The original batch was run_20261201T023120Z. The scripts below document the original workflow. Repeating the original human review and raw scoring requires the corresponding private pilot files, labels and frozen sample.

- [Configuration](config/analysis.R) sets the time window, flairs and seeds.
- [Validation](scripts/03_validate.R) compares preprocessing using the [label guide](ANNOTATION_GUIDE.md) and [protocol](VALIDATION_PROTOCOL.md).
- [Analysis](scripts/04_analyze.R) calculates scores and post-level TF-IDF. [Word totals](scripts/05_driver_words.R) rank entries by weight times count. [Rescoring](scripts/06_focus_review.R) pools selected noun forms for TF-IDF and changes four exact dictionary entries for sentiment.
- [Sensitivity checks](scripts/07_sensitivity.R) accept a prepared sample.rds path and verify the original and four-word scores against the archived numbers before writing sensitivity.csv. The seven-word check adds credit, money and interest.

The raw analysis also uses readxl, tidytext, data.table, sentimentr 2.9.0, lexicon 1.3.2, commonmark 2.0.0 and stringi 1.8.9. The validation script checks package versions. The public build starts from the exported data.
