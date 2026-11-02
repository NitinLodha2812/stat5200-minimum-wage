# Table 6. effects of the minimum wage increase on other outcomes
# columns (i) to (iii) are mean changes for stores with the outcome in both waves
# columns (iv) to (vi) regress the change on the NJ dummy or the wage gap, with chain and
# ownership controls, and column (vi) adds region dummies

source(here::here("code", "replication", "functions.R"))
d = read_clean()

outcomes = list(
  "1. Full-time workers (%)" = c("pct_ft", "pct_ft2"),
  "2. Hours open per weekday" = c("hrsopen", "hrsopen2"),
  "3. Cash registers" = c("nregs", "nregs2"),
  "4. Registers open at 11am" = c("nregs11", "nregs112"),
  "5. Low-price meal program (%)" = c("meal_low", "meal_low2"),
  "6. Free meal program (%)" = c("meal_free", "meal_free2"),
  "7. Low-price and free meals (%)" = c("meal_both", "meal_both2"),
  "8. Weeks to first raise" = c("inctime", "inctime2"),
  "9. Usual first raise ($)" = c("firstinc", "firstin2"),
  "10. Slope of wage profile (% per week)" = c("slope", "slope2"))
for (w in c("", "2")) {
  m = d[[paste0("meals", w)]]
  d[[paste0("meal_low", w)]] = 100 * (m == 2)
  d[[paste0("meal_free", w)]] = 100 * (m == 1)
  d[[paste0("meal_both", w)]] = 100 * (m == 3)
}

pub = rbind(c(2.64, -4.65, 7.29, 7.30, 33.64, 20.28), c(-0.00, 0.11, -0.11, -0.11, -0.24, 0.04),
            c(-0.04, 0.13, -0.17, -0.18, -0.31, 0.29), c(-0.03, -0.20, 0.17, 0.17, 0.15, -0.47),
            c(-4.67, -1.28, -3.39, -2.01, -30.31, -33.15), c(8.41, 6.41, 2.00, 0.49, 29.90, 36.91),
            c(-4.04, -5.13, 1.09, 1.20, -11.87, -19.19), c(3.77, 1.26, 2.51, 2.21, 4.02, -5.10),
            c(-0.01, -0.02, 0.01, 0.01, 0.03, 0.03), c(-0.10, -0.11, 0.01, 0.01, -0.09, -0.08))
columns = c("NJ change", "PA change", "NJ-PA", "NJ dummy", "Wage gap", "Wage gap with regions")

table6 = do.call(rbind, lapply(seq_along(outcomes), function(i) {
  v = outcomes[[i]]
  s = d[!is.na(d[[v[1]]]) & !is.na(d[[v[2]]]), ]
  s$chg = s[[v[2]]] - s[[v[1]]]
  a = mean_se(s$chg[s$nj == 1])
  b = mean_se(s$chg[s$nj == 0])
  g = s[!is.na(s$gap), ]
  est = list(a, b, diff_se(a, b),
             coef_se(lm(chg ~ nj + factor(chain) + co_owned, data = s), "nj"),
             coef_se(lm(chg ~ gap + factor(chain) + co_owned, data = g), "gap"),
             coef_se(lm(chg ~ gap + factor(chain) + co_owned + factor(region), data = g), "gap"))
  do.call(rbind, lapply(1:6, function(j) cmp("Table 6", names(outcomes)[i], columns[j], pub[i, j],
                                              est[[j]][["est"]], NA, est[[j]][["se"]])))
}))
save_table(table6, "table6_other_outcomes")
wide = matrix(round(table6$replicated, 2), ncol = 6, byrow = TRUE,
              dimnames = list(names(outcomes), columns))
print(wide)
cat("\nCells within 0.05 of the published value:", sum(abs(table6$published - table6$replicated) <= 0.05),
    "of", nrow(table6), "\n")
