# LaTeX versions of Tables 1 to 5 for the report, written from the CSV results

source(here::here("code", "project", "functions.R"))

tdir = here("results", "project", "tables")
rd = function(name) read.csv(file.path(tdir, paste0(name, ".csv")))
f = function(x, k = 2) ifelse(is.na(x), "", gsub("-", "$-$", formatC(ifelse(round(x, k) == 0, 0, x), format = "f", digits = k)))
fp = function(p) formatC(p, format = "f", digits = 2)
big = function(x) formatC(round(x), format = "d", big.mark = ",")
write_tex = function(lines, name) writeLines(lines, file.path(tdir, paste0(name, ".tex")))
row = function(...) paste0(paste(..., sep = " & "), " \\\\")

# Table 1
t1 = rd("table1_descriptives")
lab1 = c(emp = "Employment", estabs = "Establishments", wkly_wage = "Average weekly wage (\\$)")
l1 = c()
for (ind in c("fastfood", "fullservice")) {
  l1 = c(l1, paste0("\\multicolumn{5}{l}{\\textit{", c(fastfood = "Limited-service (fast-food) restaurants",
         fullservice = "Full-service restaurants")[ind], "}} \\\\"))
  x = t1[t1$industry == ind, ]
  for (i in seq_len(nrow(x))) {
    l1 = c(l1, row(paste0("\\quad ", lab1[x$variable[i]]), big(x$ca_2023q3[i]), paste0(f(x$ca_change[i], 1), "\\%"),
                   big(x$us_2023q3[i]), paste0(f(x$us_change[i], 1), "\\%")))
  }
}
write_tex(l1, "table1_descriptives")

# Table 2
t2 = rd("table2_did")
write_tex(sapply(seq_len(nrow(t2)), function(i) with(t2[i, ],
  row(outcome, f(post), f(anticipation), fp(p_perm), fp(p_perm_std), f(rmse_pre)))), "table2_did")

# Table 3
t3 = rd("table3_synthetic_control")
write_tex(sapply(seq_len(nrow(t3)), function(i) with(t3[i, ],
  row(ifelse(i %% 2 == 1, outcome, ""), sub(" to 2023Q3", "", pre_period), f(post), fp(p_post), fp(p_ratio), f(rmspe_pre),
      gsub("%", "\\%", paste(head(strsplit(weights, " ")[[1]], 6), collapse = " "), fixed = TRUE)))), "table3_synthetic_control")

# Table 4
t4 = rd("table4_county_bite")
l4 = c()
for (o in unique(t4$outcome)) {
  x = t4[t4$outcome == o, ]
  l4 = c(l4, row(o, f(x$post[1]), f(x$post[2]), f(x$post[3])),
         row("", paste0("(", f(x$se[1]), ")"), paste0("(", f(x$se[2]), ")"), paste0("(", f(x$se[3]), ")")))
}
write_tex(l4, "table4_county_bite")

# Table 5
t5 = rd("table5_robustness")
l5 = c()
for (s in unique(t5$spec)) {
  x = t5[t5$spec == s, ]
  g = function(o, v) x[[v]][x$outcome == o]
  l5 = c(l5, row(gsub("$", "\\$", s, fixed = TRUE), f(g("Fast-food employment", "post")), fp(g("Fast-food employment", "p_perm")),
                 f(g("Triple difference", "post")), fp(g("Triple difference", "p_perm")),
                 f(g("Fast-food weekly wage", "post")), fp(g("Fast-food weekly wage", "p_perm"))))
}
write_tex(l5, "table5_robustness")
cat("Wrote LaTeX tables to", tdir, "\n")
