# Synthetic California: a weighted average of other states that tracks California before the law

source(here::here("code", "project", "functions.R"))
library(quadprog)

d = read.csv(here("data", "clean", "state_panel_analysis.csv"), colClasses = c(state = "character", unit = "character"))
d = d[d$t >= 2019, ]

# matrix of one outcome, quarters in rows and states in columns, minus each state's 2023Q3 value
wide_of = function(v) {
  w = reshape(d[, c("unit", "t", v)], idvar = "t", timevar = "unit", direction = "wide")
  w = w[order(w$t), ]
  Y = as.matrix(w[, -1])
  colnames(Y) = sub(paste0(v, "."), "", colnames(Y), fixed = TRUE)
  rownames(Y) = w$t
  sweep(Y, 2, Y[as.character(base_q), ])
}

# nonnegative weights that sum to one and minimize the pre-period squared gap
synth = function(Y, target, donors, pre) {
  X = Y[pre, donors]
  D = crossprod(X) + diag(1e-8 * mean(diag(crossprod(X))), ncol(X))
  w = solve.QP(D, crossprod(X, Y[pre, target]), cbind(1, diag(ncol(X))), c(1, rep(0, ncol(X))), meq = 1)$solution
  w = pmax(w, 0)
  w = w / sum(w)
  gap = drop(Y[, target] - Y[, donors] %*% w)
  tt = as.numeric(rownames(Y))
  list(w = setNames(w, donors), gap = setNames(gap, tt), rmspe_pre = sqrt(mean(gap[pre]^2)),
       post = mean(gap[tt >= start_q]), rmspe_post = sqrt(mean(gap[tt >= start_q]^2)))
}

tt = sort(unique(d$t))
pres = list("2022Q1 to 2023Q3" = tt >= first_q & tt <= base_q,
            "2019Q1 to 2023Q3" = tt <= base_q)
outcomes = c(emp_ff = "Fast-food employment", emp_fs = "Full-service employment",
             gap = "Triple difference", wage_ff = "Fast-food weekly wage")
rows = list()
paths = list()
for (v in names(outcomes)) {
  Y = wide_of(v)
  donors = setdiff(colnames(Y), ca)
  for (k in names(pres)) {
    s = synth(Y, ca, donors, pres[[k]])
    pl = t(sapply(donors, function(j) {
      r = synth(Y, j, setdiff(donors, j), pres[[k]])
      c(post = r$post, ratio = r$rmspe_post / r$rmspe_pre)
    }))
    top = sort(s$w[s$w > 0.02], decreasing = TRUE)
    rows[[length(rows) + 1]] = data.frame(outcome = outcomes[[v]], pre_period = k, post = s$post,
      p_post = (1 + sum(abs(pl[, "post"]) >= abs(s$post))) / (1 + nrow(pl)),
      rmspe_pre = s$rmspe_pre,
      p_ratio = (1 + sum(pl[, "ratio"] >= s$rmspe_post / s$rmspe_pre)) / (1 + nrow(pl)),
      weights = paste(sprintf("%s %.0f%%", state_abb[names(top)], 100 * top), collapse = " "))
    paths[[length(paths) + 1]] = data.frame(outcome = v, pre_period = k, t = tt, california = Y[, ca],
                                            synthetic = Y[, ca] - s$gap)
  }
}
tab3 = do.call(rbind, rows)
save_table(tab3, "table3_synthetic_control")
paths = do.call(rbind, paths)
save_table(paths, "synthetic_paths")
cat("Table 3. Synthetic control, mean gap over 2024Q2 to 2026Q1 (log points x 100)\n")
print(tab3[, -ncol(tab3)], digits = 3, row.names = FALSE)
cat("\nWeights:\n")
cat(paste(tab3$outcome, tab3$pre_period, tab3$weights, sep = " | "), sep = "\n")

pdf(here("results", "project", "figures", "figure4_synthetic.pdf"), width = 8, height = 5.6)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 0.5), mgp = c(2.3, 0.7, 0), cex.axis = 0.8)
for (v in names(outcomes)) {
  p = paths[paths$outcome == v & paths$pre_period == names(pres)[1] & paths$t >= first_q, ]
  plot(p$t, p$california, type = "b", pch = 19, col = "#1f4e9c", ylim = range(c(p$california, p$synthetic)),
       xlab = "Quarter", ylab = "Log points x 100 (2023Q3 = 0)", main = outcomes[v], font.main = 1, cex.main = 0.95)
  lines(p$t, p$synthetic, type = "b", pch = 1, lty = 2, col = "#c0392b")
  abline(v = c(base_q + 0.125, start_q - 0.125), lty = 3, col = "grey50")
  if (v == "emp_ff") legend("bottomleft", c("California", "Synthetic California"), pch = c(19, 1), lty = 1:2,
                            col = c("#1f4e9c", "#c0392b"), bty = "n", cex = 0.8)
}
invisible(dev.off())
