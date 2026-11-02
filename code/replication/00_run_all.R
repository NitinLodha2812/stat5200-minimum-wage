# Runs the whole Card and Krueger (1994) replication from the raw data
# open R in the project folder and run: source("code/replication/00_run_all.R")

library(here)
scripts = c("01_clean_data.R", "02_table2_figure1.R", "03_table3.R", "04_table4.R",
            "05_table5.R", "06_table6.R", "07_table7.R", "08_figures.R", "09_latex_tables.R")
for (s in scripts) {
  cat("\n==========", s, "==========\n")
  source(here("code", "replication", s), echo = FALSE)
}
writeLines(capture.output(sessionInfo()), here("results", "session_info.txt"))
