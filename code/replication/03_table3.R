# Table 3. average FTE employment per store before and after the rise in the New Jersey minimum wage

source(here::here("code", "replication", "functions.R"))
d = read_clean()

groups = list(PA = d$nj == 0, NJ = d$nj == 1,
              low = d$wage_group %in% "low", mid = d$wage_group %in% "mid",
              high = d$wage_group %in% "high")
pairs = list("NJ-PA" = c("NJ", "PA"), "low-high" = c("low", "high"), "mid-high" = c("mid", "high"))

# row 3 changes use all available stores in each wave, with standard errors clustered by store
stacked = function(g1, g2 = NULL) {
  keep = if (is.null(g2)) groups[[g1]] else groups[[g1]] | groups[[g2]]
  s = d[keep, ]
  in_g1 = groups[[g1]][keep]
  long = rbind(data.frame(id = s$sheet, g = in_g1, post = 0, y = s$fte),
               data.frame(id = s$sheet, g = in_g1, post = 1, y = s$fte2))
  long = long[!is.na(long$y), ]
  if (is.null(g2)) {
    fit = lm(y ~ post, data = long)
    c(est = coef(fit)[["post"]], se = cluster_se(fit, long$id, "post"))
  } else {
    fit = lm(y ~ g * post, data = long)
    c(est = coef(fit)[["gTRUE:post"]], se = cluster_se(fit, long$id, "gTRUE:post"))
  }
}

# rows 4 and 5 use stores with employment in both waves
balanced = function(g, after) {
  k = groups[[g]] & !is.na(d$fte) & !is.na(after)
  mean_se(after[k] - d$fte[k])
}
fte2_tc0 = ifelse(d$temp_closed == 1, 0, d$fte2)

cell = function(row, g) {
  if (g %in% names(groups)) {
    switch(row,
      mean_se(d$fte[groups[[g]]]),
      mean_se(d$fte2[groups[[g]]]),
      stacked(g),
      balanced(g, d$fte2),
      balanced(g, fte2_tc0))
  } else {
    p = pairs[[g]]
    switch(row,
      diff_se(mean_se(d$fte[groups[[p[1]]]]), mean_se(d$fte[groups[[p[2]]]])),
      diff_se(mean_se(d$fte2[groups[[p[1]]]]), mean_se(d$fte2[groups[[p[2]]]])),
      stacked(p[1], p[2]),
      diff_se(balanced(p[1], d$fte2), balanced(p[2], d$fte2)),
      diff_se(balanced(p[1], fte2_tc0), balanced(p[2], fte2_tc0)))
  }
}

columns = c("PA", "NJ", "NJ-PA", "low", "mid", "high", "low-high", "mid-high")
row_names = c("1. FTE before", "2. FTE after", "3. Change in mean FTE",
              "4. Change, balanced sample", "5. Change, temporarily closed = 0")
pub_est = rbind(c(23.33, 20.44, -2.89, 19.56, 20.08, 22.25, -2.69, -2.17),
                c(21.17, 21.03, -0.14, 20.88, 20.96, 20.21, 0.67, 0.75),
                c(-2.16, 0.59, 2.76, 1.32, 0.87, -2.04, 3.36, 2.91),
                c(-2.28, 0.47, 2.75, 1.21, 0.71, -2.16, 3.36, 2.87),
                c(-2.28, 0.23, 2.51, 0.90, 0.49, -2.39, 3.29, 2.88))
pub_se = rbind(c(1.35, 0.51, 1.44, 0.77, 0.84, 1.14, 1.37, 1.41),
               c(0.94, 0.52, 1.07, 1.01, 0.76, 1.03, 1.44, 1.27),
               c(1.25, 0.54, 1.36, 0.95, 0.84, 1.14, 1.48, 1.41),
               c(1.25, 0.48, 1.34, 0.82, 0.69, 1.01, 1.30, 1.22),
               c(1.25, 0.49, 1.35, 0.87, 0.69, 1.02, 1.34, 1.23))

table3 = do.call(rbind, lapply(1:5, function(r) do.call(rbind, lapply(seq_along(columns), function(j) {
  x = cell(r, columns[j])
  cmp("Table 3", row_names[r], columns[j], pub_est[r, j], x[["est"]], pub_se[r, j], x[["se"]])
}))))
save_table(table3, "table3_did")

wide = function(v) matrix(round(table3[[v]], 2), nrow = 5, byrow = TRUE, dimnames = list(row_names, columns))
cat("Replicated estimates\n")
print(wide("replicated"))
cat("\nReplicated standard errors\n")
print(wide("replicated_se"))
cat("\nLargest gap between published and replicated estimate:",
    max(abs(table3$published - table3$replicated)), "\n")
