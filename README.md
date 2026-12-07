# Debt, Housing, and Saving

Yuxuan Li · SURVMETH 727 · Fall 2026

I compared sentiment scores for 600 posts from Reddit’s r/personalfinance in January 2026. Saving posts scored highest. The gap between Saving and Debt fell from 0.086 to 0.046 when I gave four common financial words zero weight.

## Paper and slides

- [Final report (PDF)](report.pdf)
- [Presentation slides (PDF)](presentation.pdf)
- [Editable presentation (PowerPoint)](presentation.pptx)

To reproduce the paper, open [report.Rmd](report.Rmd) in RStudio and select **Knit**. The report uses the included CSV files and [figures.R](scripts/figures.R). You need Pandoc and a LaTeX installation such as TinyTeX.

Alternatively, run these commands in R from the project folder.

```r
install.packages(c("rmarkdown", "knitr", "ggplot2"))
rmarkdown::render("report.Rmd")
```

## Data

- `flow_counts.csv` and `group_counts.csv` show exclusions, sample sizes and random seeds.
- `scores.csv` contains one row per post. The four columns named after words change one weight at a time. The **four** column changes all four together. **Expanded** also changes credit, money and interest.
- `tfidf_display.csv` lists the six leading terms per topic. `driver_words.csv` lists the five largest positive and negative dictionary totals per topic before sentence adjustments.
- `validation_rows.csv` contains the reader’s labels and dictionary scores. The same 39 posts appear under both cleaning methods. The remaining 15 appear once. Method A retains punctuation and normalizes spacing. Method B also removes formatting and URLs. The reader judged the overall tone of the title and body, treating factual questions and mixed feelings without a clear direction as neutral.

## Repeat the text analysis

[collect.R](scripts/collect.R) downloads posts from [Arctic Shift](https://github.com/ArthurHeitmann/arctic_shift/blob/master/api/README.md), removes duplicates and samples 200 posts per topic. [analyze.R](scripts/analyze.R) calculates sentiment, word totals and TF-IDF. Run these optional steps from the project folder.

```r
install.packages(c("httr2", "jsonlite", "dplyr", "stringi", "commonmark",
                   "sentimentr", "lexicon", "data.table", "tidytext"))
```

```sh
Rscript scripts/collect.R
Rscript scripts/analyze.R
```

New results go to `private/` so the original report inputs stay intact. The archive can change over time. The original analysis used sentimentr 2.9.0 and lexicon 1.3.2. The repository includes the human judgments and numeric results without the original posts or user identifiers.
