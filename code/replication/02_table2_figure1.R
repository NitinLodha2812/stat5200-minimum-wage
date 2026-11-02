# Table 2 (means of key variables by state) and Figure 1 (starting wage distributions)

source(here::here("code", "replication", "functions.R"))
d = read_clean()
nj = d$nj == 1
pa = d$nj == 0

# published values: NJ mean, NJ se, PA mean, PA se, t statistic
pub = list(
  "Burger King (%)"                 = c(41.1, NA, 44.3, NA, -0.5),
  "KFC (%)"                         = c(20.5, NA, 15.2, NA, 1.2),
  "Roy Rogers (%)"                  = c(24.8, NA, 21.5, NA, 0.6),
  "Wendy's (%)"                     = c(13.6, NA, 19.0, NA, -1.1),
  "Company-owned (%)"               = c(34.1, NA, 35.4, NA, -0.2),
  "Wave 1 FTE employment"           = c(20.4, 0.51, 23.3, 1.35, -2.0),
  "Wave 1 full-time employees (%)"  = c(32.8, 1.3, 35.0, 2.7, -0.7),
  "Wave 1 starting wage"            = c(4.61, 0.02, 4.63, 0.04, -0.4),
  "Wave 1 wage = $4.25 (%)"         = c(30.5, 2.5, 32.9, 5.3, -0.4),
  "Wave 1 price of full meal"       = c(3.35, 0.04, 3.04, 0.07, 4.0),
  "Wave 1 hours open (weekday)"     = c(14.4, 0.2, 14.5, 0.3, -0.3),
  "Wave 1 recruiting bonus (%)"     = c(23.6, 2.3, 29.1, 5.1, -1.0),
  "Wave 2 FTE employment"           = c(21.0, 0.52, 21.2, 0.94, -0.2),
  "Wave 2 full-time employees (%)"  = c(35.9, 1.4, 30.4, 2.8, 1.8),
  "Wave 2 starting wage"            = c(5.08, 0.01, 4.62, 0.04, 10.8),
  "Wave 2 wage = $4.25 (%)"         = c(0.0, NA, 25.3, 4.9, NA),
  "Wave 2 wage = $5.05 (%)"         = c(85.2, 2.0, 1.3, 1.3, 36.1),
  "Wave 2 price of full meal"       = c(3.41, 0.04, 3.03, 0.07, 5.0),
  "Wave 2 hours open (weekday)"     = c(14.4, 0.2, 14.7, 0.3, -0.8),
  "Wave 2 recruiting bonus (%)"     = c(20.3, 2.3, 23.4, 4.9, -0.6))

vars = list(
  100 * (d$chain == 1), 100 * (d$chain == 2), 100 * (d$chain == 3), 100 * (d$chain == 4),
  100 * d$co_owned, d$fte, d$pct_ft, d$wage_st, 100 * (d$wage_st == 4.25), d$price,
  d$hrsopen, 100 * d$bonus, d$fte2, d$pct_ft2, d$wage_st2, 100 * (d$wage_st2 == 4.25),
  100 * (d$wage_st2 == 5.05), d$price2, d$hrsopen2, 100 * d$special2)

rows = lapply(seq_along(vars), function(i) {
  a = mean_se(vars[[i]][nj])
  b = mean_se(vars[[i]][pa])
  t = (a[["est"]] - b[["est"]]) / sqrt(a[["se"]]^2 + b[["se"]]^2)
  p = pub[[i]]
  data.frame(variable = names(pub)[i],
             NJ_published = p[1], NJ_replicated = round(a[["est"]], 2),
             PA_published = p[3], PA_replicated = round(b[["est"]], 2),
             t_published = p[5], t_replicated = round(t, 1))
})
table2 = do.call(rbind, rows)
save_table(table2, "table2_means")
print(table2, row.names = FALSE)

# Figure 1. share of stores at each starting wage in 10 cent bins. as in the paper each bar
# is labeled by the top of its range, so a wage of $4.50 counts in the 4.55 bar
bins = seq(4.25, 5.55, by = 0.10)
share = function(w) {
  w = w[!is.na(w)]
  k = pmin(pmax(ceiling(round((w - 4.25) / 0.10, 6)) + 1, 1), length(bins))
  100 * tabulate(k, length(bins)) / length(w)
}
draw_figure1 = function(file, width, height, layout) {
  pdf(here("results", "figures", file), width = width, height = height)
  par(mfrow = layout, mar = c(4, 4.5, 2.5, 1))
  for (wave in 1:2) {
    w = if (wave == 1) d$wage_st else d$wage_st2
    m = rbind(share(w[nj]), share(w[pa]))
    barplot(m, beside = TRUE, names.arg = sprintf("%.2f", bins), col = c("black", "gray75"),
            ylab = "Percent of stores", xlab = "Starting wage ($)",
            main = if (wave == 1) "February 1992 (before)" else "November 1992 (after)",
            ylim = c(0, if (wave == 1) 40 else 100), cex.names = 0.8, las = 2)
    legend("topright", c("New Jersey", "Pennsylvania"), fill = c("black", "gray75"), bty = "n")
  }
  invisible(dev.off())
}
draw_figure1("figure1_wages.pdf", 8, 6.5, c(2, 1))         # same layout as the paper
draw_figure1("figure1_wages_wide.pdf", 11, 4.2, c(1, 2))   # side by side for the slides
