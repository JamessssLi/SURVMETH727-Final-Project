dir.create("outputs",showWarnings=FALSE)
for (doc in c("report.Rmd","presentation.Rmd"))
  rmarkdown::render(doc,output_dir="outputs",quiet=TRUE)
