# LaTeX tables for the slides, built from the CSV files in results/tables

source(here::here("code", "replication", "functions.R"))
rt = function(f) read.csv(here("results", "tables", paste0(f, ".csv")))
f2 = function(x, k = 2) ifelse(is.na(x), "", formatC(x, format = "f", digits = k))
write_tex = function(lines, name) writeLines(lines, here("results", "tables", paste0(name, ".tex")))

# scorecard. how many estimates match the paper within a tolerance
t2 = rt("table2_means")
score = function(name, pub, rep, tol) c(name, length(pub), sum(abs(pub - rep) <= tol))
x3 = rt("table3_did")
x4 = rt("table4_regressions")
x5 = rt("table5_robustness")
x6 = rt("table6_other_outcomes")
x7 = rt("table7_prices")
rows = list(
  score("Table 2 means", c(t2$NJ_published, t2$PA_published), c(t2$NJ_replicated, t2$PA_replicated), 0.05),
  score("Table 3 DiD", x3$published, x3$replicated, 0.01),
  score("Table 4 regressions", x4$published, x4$replicated, 0.01),
  score("Table 5 robustness", x5$published, x5$replicated, 0.05),
  score("Table 6 other outcomes", x6$published, x6$replicated, 0.05),
  score("Table 7 prices", x7$published, x7$replicated, 0.005))
tol = c("0.05", "0.01", "0.01", "0.05", "0.05", "0.005")
write_tex(c("\\begin{tabular}{lrrr}", "\\toprule",
            "Table & Estimates & Match & Within \\\\", "\\midrule",
            sapply(seq_along(rows), function(i) sprintf("%s & %s & %s & %s \\\\", rows[[i]][1],
                   rows[[i]][2], rows[[i]][3], tol[i])),
            "\\bottomrule", "\\end{tabular}"), "scorecard")
sc = do.call(rbind, rows)
cat("Scorecard\n")
print(data.frame(table = sc[, 1], estimates = sc[, 2], match = sc[, 3], within = tol))

# Table 3 key cells
t3 = rt("table3_did")
pick = function(row, col) t3[startsWith(t3$row, row) & t3$column == col, ]
line3 = function(label, row) {
  cells = sapply(c("PA", "NJ", "NJ-PA", "low", "high", "low-high"), function(col) {
    x = pick(row, col)
    sprintf("%s / %s", f2(x$published), f2(x$replicated))
  })
  paste(label, "&", paste(cells, collapse = " & "), "\\\\")
}
write_tex(c("\\begin{tabular}{lcccccc}", "\\toprule",
            " & PA & NJ & NJ$-$PA & \\$4.25 & $\\geq$\\$5.00 & Low$-$high \\\\", "\\midrule",
            line3("FTE before", "1."), line3("FTE after", "2."), line3("Change", "3."),
            line3("Change, balanced", "4."), "\\bottomrule", "\\end{tabular}"), "table3_key")

# Table 4
t4 = rt("table4_regressions")
cells = function(est, se) sprintf("%s (%s)", f2(est), f2(se))
write_tex(c("\\begin{tabular}{lccccc}", "\\toprule",
            " & (i) & (ii) & (iii) & (iv) & (v) \\\\", "\\midrule",
            paste("Regressor &", paste(ifelse(t4$variable == "New Jersey dummy", "NJ", "Gap"), collapse = " & "), "\\\\"),
            paste("Published &", paste(cells(t4$published, t4$published_se), collapse = " & "), "\\\\"),
            paste("Replicated &", paste(cells(t4$replicated, t4$replicated_se), collapse = " & "), "\\\\"),
            paste("Robust se &", paste(sprintf("(%s)", f2(t4$robust_se)), collapse = " & "), "\\\\"),
            "Chain and ownership & no & yes & no & yes & yes \\\\",
            "Region & no & no & no & no & yes \\\\",
            "\\bottomrule", "\\end{tabular}"), "table4")

# Table 5 selected rows and Table 7
t5 = rt("table5_robustness")
r5 = function(prefix) {
  x = t5[startsWith(t5$row, prefix) & t5$column %in% c("Change: NJ dummy", "Change: wage gap"), ]
  paste(sprintf("%s / %s", f2(x$published), f2(x$replicated)), collapse = " & ")
}
t7 = rt("table7_prices")
write_tex(c("\\begin{tabular}{lcc}", "\\toprule",
            "Employment check & NJ dummy & Wage gap \\\\", "\\midrule",
            paste("Base model &", r5("1."), "\\\\"),
            paste("Exclude managers &", r5("3."), "\\\\"),
            paste("Exclude shore stores &", r5("6."), "\\\\"),
            paste("Exclude hard-to-reach stores &", r5("8."), "\\\\"),
            "\\midrule",
            "Log meal price & NJ dummy & Wage gap \\\\", "\\midrule",
            sprintf("With chain controls & %s / %s & %s / %s \\\\", f2(t7$published[2], 3), f2(t7$replicated[2], 3),
                    f2(t7$published[4], 3), f2(t7$replicated[4], 3)),
            "\\bottomrule", "\\end{tabular}"), "robustness_prices")
cat("\nLaTeX tables written to results/tables\n")
