# Difference in differences and event studies for California against the other states,
# with a triple difference that uses California's full-service restaurants. Inference is by
# permutation over the 50 other states because there is a single treated state

source(here::here("code", "project", "functions.R"))

st = read.csv(here("data", "clean", "qcew_state_quarter.csv"), colClasses = c(state = "character"))
ff = st[st$industry == "fastfood", ]
fs = st[st$industry == "fullservice", ]
d = merge(ff[, c("state", "t", "emp", "wkly_wage", "estabs")], fs[, c("state", "t", "emp", "wkly_wage")],
          by = c("state", "t"), suffixes = c("_ff", "_fs"))
d$unit = d$state
d = d[order(d$unit, d$t), ]

# outcomes in logs times 100, each with its own seasonal pattern removed
raw_y = list(emp_ff = log(d$emp_ff), emp_fs = log(d$emp_fs), gap = log(d$emp_ff) - log(d$emp_fs),
             wage_ff = log(d$wkly_wage_ff), wage_fs = log(d$wkly_wage_fs), estabs_ff = log(d$estabs))
for (v in names(raw_y)) {
  d[[paste0(v, "_raw")]] = 100 * raw_y[[v]]
  d[[v]] = 100 * deseason(raw_y[[v]], d$t, d$unit)
}
# weights: each state's 2023Q3 fast-food employment, so the comparison is close to the
# employment-weighted rest of the country
w0 = d$emp_ff[d$t == base_q]
names(w0) = d$unit[d$t == base_q]
d$w = w0[d$unit]
write.csv(d, here("data", "clean", "state_panel_analysis.csv"), row.names = FALSE)

main = d[d$t >= first_q, ]
labels = c(emp_ff = "Fast-food employment", emp_fs = "Full-service employment",
           gap = "Triple difference", wage_ff = "Fast-food weekly wage",
           wage_fs = "Full-service weekly wage", estabs_ff = "Fast-food establishments")
res = lapply(names(labels), function(v) placebo_did(main, v, ca, "w"))
names(res) = names(labels)

tab2 = data.frame(outcome = labels, post = sapply(res, function(r) r$est$post),
                  anticipation = sapply(res, function(r) r$est$ant),
                  p_perm = sapply(res, `[[`, "p"), p_perm_std = sapply(res, `[[`, "p_std"),
                  placebo_sd = sapply(res, function(r) sd(r$placebo[, "post"])),
                  rmse_pre = sapply(res, function(r) r$est$rmse_pre))
save_table(tab2, "table2_did")
cat("Table 2. California minus other states, log points x 100, base 2023Q3, sample 2022Q1 to 2026Q1\n")
print(tab2, digits = 3, row.names = FALSE)

# own-wage elasticity of fast-food employment implied by the two pooled estimates
el = res$emp_ff$est$post / res$wage_ff$est$post
cat("\nImplied own-wage elasticity (employment effect / wage effect):", round(el, 2), "\n")

# event study paths with the 5th to 95th percentile band of the placebo states
paths = do.call(rbind, lapply(c("emp_ff", "emp_fs", "gap", "wage_ff"), function(v) {
  pl = sapply(setdiff(unique(main$unit), ca), function(j) did_one(main[main$unit != ca, ], v, j, "w")$path)
  data.frame(outcome = v, t = as.numeric(names(res[[v]]$est$path)), california = res[[v]]$est$path,
             placebo_p05 = apply(pl, 1, quantile, 0.05), placebo_p95 = apply(pl, 1, quantile, 0.95))
}))
save_table(paths, "event_study_paths")

pdf(here("results", "project", "figures", "figure2_event_study.pdf"), width = 8, height = 5.6)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 0.5), mgp = c(2.3, 0.7, 0), cex.axis = 0.8)
for (v in c("wage_ff", "emp_ff", "emp_fs", "gap")) {
  p = paths[paths$outcome == v, ]
  plot(p$t, p$california, type = "n", ylim = range(c(p$placebo_p05, p$placebo_p95, p$california)),
       xlab = "Quarter", ylab = "Log points x 100", main = labels[v], font.main = 1, cex.main = 0.95)
  polygon(c(p$t, rev(p$t)), c(p$placebo_p05, rev(p$placebo_p95)), col = "grey88", border = NA)
  abline(h = 0, col = "grey40")
  abline(v = c(base_q + 0.125, start_q - 0.125), lty = 3, col = "grey50")
  lines(p$t, p$california, type = "b", pch = 19, col = "#1f4e9c")
}
invisible(dev.off())

# placebo distribution of the pooled fast-food employment estimate
pl = res$emp_ff$placebo
pdf(here("results", "project", "figures", "figure3_placebo_states.pdf"), width = 7, height = 3.4)
par(mar = c(4, 4, 1, 1), mgp = c(2.3, 0.7, 0), cex.axis = 0.8)
o = order(pl[, "post"])
plot(pl[o, "post"], seq_along(o), pch = 1, col = "grey40", yaxt = "n", ylab = "",
     xlim = range(c(pl[, "post"], res$emp_ff$est$post)), xlab = "Pooled post estimate, fast-food employment (log points x 100)")
points(res$emp_ff$est$post, sum(pl[, "post"] < res$emp_ff$est$post) + 0.5, pch = 19, col = "#c0392b", cex = 1.4)
text(pl[o, "post"], seq_along(o), state_abb[rownames(pl)[o]], pos = 4, cex = 0.5, col = "grey40")
abline(v = 0, col = "grey40")
legend("bottomright", c("California", "Placebo states"), pch = c(19, 1), col = c("#c0392b", "grey40"), bty = "n", cex = 0.8)
invisible(dev.off())
