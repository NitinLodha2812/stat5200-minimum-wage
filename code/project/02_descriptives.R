# Table 1 and Figure 1: California against the other states before and after the $20 wage

source(here::here("code", "project", "functions.R"))

st = read.csv(here("data", "clean", "qcew_state_quarter.csv"), colClasses = c(state = "character"))
st$ca = st$state == ca
agg = aggregate(cbind(emp, estabs, wages) ~ industry + t + ca, data = st, FUN = sum)
agg$wkly_wage = agg$wages / agg$emp / 13

# levels in 2023Q3 and percent changes to 2025Q3 (two years later, same season)
get = function(ind, q, is_ca, v) agg[agg$industry == ind & agg$t == q & agg$ca == is_ca, v]
tab1 = do.call(rbind, lapply(c("fastfood", "fullservice"), function(ind) {
  do.call(rbind, lapply(c("emp", "estabs", "wkly_wage"), function(v) {
    data.frame(industry = ind, variable = v,
               ca_2023q3 = get(ind, base_q, TRUE, v), ca_change = 100 * (get(ind, 2025.5, TRUE, v) / get(ind, base_q, TRUE, v) - 1),
               us_2023q3 = get(ind, base_q, FALSE, v), us_change = 100 * (get(ind, 2025.5, FALSE, v) / get(ind, base_q, FALSE, v) - 1))
  }))
}))
save_table(tab1, "table1_descriptives")
cat("Table 1. 2023Q3 levels and percent change to 2025Q3 (US = other 49 states and DC)\n")
print(tab1, digits = 4, row.names = FALSE)

# Figure 1: employment and weekly wage indexes (2023Q3 = 100), not seasonally adjusted
idx = function(ind, v) {
  x = agg[agg$industry == ind, c("t", "ca", v)]
  x$index = 100 * x[[v]] / ave(ifelse(x$t == base_q, x[[v]], NA), x$ca, FUN = function(z) max(z, na.rm = TRUE))
  x
}
pdf(here("results", "project", "figures", "figure1_trends.pdf"), width = 9, height = 3.3)
par(mfrow = c(1, 3), mar = c(4, 4, 2, 0.5), mgp = c(2.3, 0.7, 0), cex.axis = 0.85)
panels = list(c("fastfood", "emp", "Fast-food employment"), c("fullservice", "emp", "Full-service employment"),
              c("fastfood", "wkly_wage", "Fast-food weekly wage"))
for (p in panels) {
  x = idx(p[1], p[2])
  x = x[x$t >= first_q, ]
  plot(index ~ t, data = x[x$ca, ], type = "b", pch = 19, col = "#1f4e9c", ylim = range(x$index),
       xlab = "Quarter", ylab = "Index (2023Q3 = 100)", main = p[3], font.main = 1)
  lines(index ~ t, data = x[!x$ca, ], type = "b", pch = 1, lty = 2, col = "grey30")
  abline(v = c(base_q + 0.125, start_q - 0.125), lty = 3, col = "grey50")
}
legend("topleft", c("California", "Other states"), pch = c(19, 1), lty = 1:2, col = c("#1f4e9c", "grey30"),
       bty = "n", cex = 0.9)
invisible(dev.off())
