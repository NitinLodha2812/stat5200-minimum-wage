# Figures for the presentation
# 1. the difference in differences picture of mean FTE employment
# 2. every replicated estimate against the published one

source(here::here("code", "replication", "functions.R"))
t3 = read.csv(here("results", "tables", "table3_did.csv"))

get3 = function(row, col) t3[startsWith(t3$row, row) & t3$column == col, ]
before = rbind(get3("1.", "NJ"), get3("1.", "PA"))
after = rbind(get3("2.", "NJ"), get3("2.", "PA"))

pdf(here("results", "figures", "figure2_did.pdf"), width = 6.5, height = 4.5)
par(mar = c(4, 4.5, 1, 1))
plot(NA, xlim = c(0.8, 2.2), ylim = c(17, 26), xaxt = "n", xlab = "",
     ylab = "Mean FTE employment per store")
axis(1, at = 1:2, labels = c("Feb 1992 (before)", "Nov 1992 (after)"))
for (i in 1:2) {
  y = c(before$replicated[i], after$replicated[i])
  se = c(before$replicated_se[i], after$replicated_se[i])
  lines(1:2, y, type = "b", pch = c(19, 1)[i], lty = i, lwd = 2)
  arrows(1:2, y - 1.96 * se, 1:2, y + 1.96 * se, angle = 90, code = 3, length = 0.04)
}
legend("topright", c("New Jersey (minimum wage up)", "Pennsylvania (no change)"),
       pch = c(19, 1), lty = 1:2, lwd = 2, bty = "n")
invisible(dev.off())

# every estimate from Tables 3, 4, 5 and 7 against its published value
tabs = c("table3_did", "table4_regressions", "table5_robustness", "table7_prices")
all = do.call(rbind, lapply(tabs, function(f) {
  x = read.csv(here("results", "tables", paste0(f, ".csv")))
  data.frame(table = f, published = x$published, replicated = x$replicated)
}))
all = all[!is.na(all$published), ]
# put each table on its own scale so small price coefficients are visible
all$scale = ave(abs(all$published), all$table, FUN = function(z) max(z))
pdf(here("results", "figures", "figure3_scorecard.pdf"), width = 5.5, height = 5)
par(mar = c(4.5, 4.5, 1, 1))
plot(all$published / all$scale, all$replicated / all$scale, pch = c(19, 17, 15, 1)[factor(all$table)],
     xlab = "Published estimate (scaled within table)", ylab = "My estimate (scaled within table)",
     xlim = c(-1, 1), ylim = c(-1, 1))
abline(0, 1, col = "gray50")
legend("topleft", c("Table 3", "Table 4", "Table 5", "Table 7"), pch = c(19, 17, 15, 1), bty = "n")
invisible(dev.off())
cat("Estimates plotted:", nrow(all), "\n")
