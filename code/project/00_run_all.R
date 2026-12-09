# Run the whole California project from the raw QCEW files. From the project folder:
#   Rscript code/project/00_run_all.R
# Console output goes to results/project/run_log.txt and package versions to session_info.txt

library(here)
dir.create(here("results", "project"), showWarnings = FALSE, recursive = TRUE)
log_file = file(here("results", "project", "run_log.txt"), open = "wt")
sink(log_file)
sink(log_file, type = "message")
for (s in c("01_build_panel.R", "02_descriptives.R", "03_event_study.R", "04_synthetic_control.R",
            "05_county_bite.R", "06_robustness.R", "07_latex_tables.R")) {
  cat("\n=====", s, "=====\n")
  source(here("code", "project", s), echo = FALSE, print.eval = TRUE)
}
sink(type = "message")
sink()
close(log_file)
writeLines(capture.output(sessionInfo()), here("results", "project", "session_info.txt"))
