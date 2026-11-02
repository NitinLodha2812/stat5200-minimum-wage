# Helper functions shared by the replication scripts

library(here)

dir.create(here("data", "clean"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("results", "tables"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("results", "figures"), showWarnings = FALSE, recursive = TRUE)

read_clean = function() read.csv(here("data", "clean", "ck_clean.csv"))

# mean, standard error and count of a variable, ignoring missing values
mean_se = function(x) {
  x = x[!is.na(x)]
  c(est = mean(x), se = sd(x) / sqrt(length(x)), n = length(x))
}

# difference of two independent means
diff_se = function(a, b) c(est = a[["est"]] - b[["est"]], se = sqrt(a[["se"]]^2 + b[["se"]]^2))

# OLS coefficient and its usual standard error
coef_se = function(fit, term) {
  s = summary(fit)$coefficients
  c(est = s[term, 1], se = s[term, 2])
}

# heteroskedasticity robust (HC1) standard error, as in Notes 03 and 04
robust_se = function(fit, term) {
  X = model.matrix(fit)
  e = resid(fit)
  w = if (is.null(weights(fit))) rep(1, length(e)) else weights(fit)
  bread = solve(crossprod(X * sqrt(w)))
  meat = crossprod(X * (w * e))
  V = bread %*% meat %*% bread * nrow(X) / (nrow(X) - ncol(X))
  sqrt(V[term, term])
}

# standard error clustered by store for data with two rows per store
cluster_se = function(fit, cluster, term) {
  X = model.matrix(fit)
  e = resid(fit)
  bread = solve(crossprod(X))
  scores = rowsum(X * e, cluster)
  G = nrow(scores)
  V = bread %*% crossprod(scores) %*% bread * G / (G - 1) * (nrow(X) - 1) / (nrow(X) - ncol(X))
  sqrt(V[term, term])
}

# p-value of the F test that drops the controls from a model
controls_p = function(full, restricted) anova(restricted, full)[2, "Pr(>F)"]

# one row of a published versus replicated comparison
cmp = function(table, row, column, pub_est, rep_est, pub_se = NA, rep_se = NA) {
  data.frame(table = table, row = row, column = column,
             published = pub_est, replicated = round(rep_est, 3),
             published_se = pub_se, replicated_se = round(rep_se, 3))
}

save_table = function(df, name) {
  write.csv(df, here("results", "tables", paste0(name, ".csv")), row.names = FALSE)
  invisible(df)
}
