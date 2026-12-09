# Settings and helper functions shared by the project scripts

library(here)

dir.create(here("data", "clean"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("results", "project", "tables"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("results", "project", "figures"), showWarnings = FALSE, recursive = TRUE)

ca = "06"
industries = c("722513" = "fastfood", "722511" = "fullservice")

# policy timing: AB 1228 was signed September 28, 2023 and the $20 wage started April 1, 2024
base_q = 2023.5        # 2023Q3, the last quarter before the law was signed
start_q = 2024.25      # 2024Q2, the first quarter with the $20 wage
first_q = 2022         # 2022Q1, the first quarter used in the main sample

# the 22 states that did not raise their minimum wage in the sample period
# (the list used by Clemens, Edwards, Meer and Nguyen 2025)
non_increasers = c("01", "05", "13", "16", "18", "19", "20", "21", "22", "28", "33",
                   "37", "38", "40", "42", "45", "47", "48", "49", "54", "55", "56")

state_abb = c("01" = "AL", "02" = "AK", "04" = "AZ", "05" = "AR", "06" = "CA", "08" = "CO",
  "09" = "CT", "10" = "DE", "11" = "DC", "12" = "FL", "13" = "GA", "15" = "HI", "16" = "ID",
  "17" = "IL", "18" = "IN", "19" = "IA", "20" = "KS", "21" = "KY", "22" = "LA", "23" = "ME",
  "24" = "MD", "25" = "MA", "26" = "MI", "27" = "MN", "28" = "MS", "29" = "MO", "30" = "MT",
  "31" = "NE", "32" = "NV", "33" = "NH", "34" = "NJ", "35" = "NM", "36" = "NY", "37" = "NC",
  "38" = "ND", "39" = "OH", "40" = "OK", "41" = "OR", "42" = "PA", "44" = "RI", "45" = "SC",
  "46" = "SD", "47" = "TN", "48" = "TX", "49" = "UT", "50" = "VT", "51" = "VA", "53" = "WA",
  "54" = "WV", "55" = "WI", "56" = "WY")

# quarter as a number (2024.25 is 2024Q2) and as a label
qlab = function(t) paste0(floor(t + 1e-9), "Q", round((t - floor(t + 1e-9)) * 4) + 1)

save_table = function(x, name) {
  write.csv(x, here("results", "project", "tables", paste0(name, ".csv")), row.names = FALSE)
}

# quarters used to estimate each unit's seasonal pattern: 2019 and 2022 to 2023Q3 (COVID years left out)
season_q = function(t) (t >= 2019 & t < 2020) | (t >= 2022 & t <= base_q)

# remove a unit's own quarter-of-year pattern. For each unit, regress y on year and quarter
# dummies over the seasonal quarters and subtract the quarter effects (mean zero over the four)
deseason = function(y, t, unit) {
  out = y
  for (u in unique(unit)) {
    i = unit == u
    s = i & season_q(t)
    yr = factor(floor(t[s] + 1e-9))
    qt = factor(round((t[s] - floor(t[s] + 1e-9)) * 4) + 1, levels = 1:4)
    b = coef(lm(y[s] ~ yr + qt - 1, contrasts = list(qt = "contr.sum")))
    q_eff = c(b[paste0("qt", 1:3)], -sum(b[paste0("qt", 1:3)]))
    q_all = round((t[i] - floor(t[i] + 1e-9)) * 4) + 1
    out[i] = y[i] - q_eff[q_all]
  }
  out
}

# difference in differences with one treated unit, unit and quarter fixed effects and
# weights fixed within unit. Returns the event study path and the pooled estimates.
# With trend = TRUE the treated unit also gets a linear trend that is fit on the quarters
# before the base quarter only (later quarters each get their own dummy) and the post
# estimate is the average gap from that projected trend
did_one = function(d, y, treated, w = NULL, base = base_q, start = start_q, trend = FALSE) {
  d$y = d[[y]]
  d$w = if (is.null(w)) 1 else d[[w]]
  d$tr = d$unit == treated
  qs = sort(unique(d$t))
  if (trend) {
    later = qs[qs > base]
    for (q in later) d[[paste0("e", q)]] = d$tr & d$t == q
    d$trend = d$tr * (d$t - base)
    m = lm(reformulate(c("factor(unit)", "factor(t)", "trend", paste0("e", later)), "y"), data = d, weights = w)
    b = coef(m)[paste0("e", later[later >= start], "TRUE")]
    return(list(post = mean(b), ant = NA, path = NULL, rmse_pre = sd(resid(m)[d$tr & d$t < base])))
  }
  d$ant = d$tr & d$t > base & d$t < start
  d$post = d$tr & d$t >= start
  pooled = lm(y ~ factor(unit) + factor(t) + ant + post, data = d, weights = w)
  for (q in setdiff(qs, base)) d[[paste0("e", q)]] = d$tr & d$t == q
  ev = lm(reformulate(c("factor(unit)", "factor(t)", paste0("e", setdiff(qs, base))), "y"),
          data = d, weights = w)
  path = sapply(qs, function(q) if (q == base) 0 else unname(coef(ev)[paste0("e", q, "TRUE")]))
  pre = qs < base
  ant = if (any(d$ant)) unname(coef(pooled)["antTRUE"]) else NA
  list(post = unname(coef(pooled)["postTRUE"]), ant = ant,
       path = setNames(path, qs), rmse_pre = sqrt(mean(path[pre]^2)))
}

# permutation (placebo-in-space) inference: give the treatment to every control unit in turn,
# using the remaining control units as its comparison group
placebo_did = function(d, y, treated, w = NULL, ...) {
  est = did_one(d, y, treated, w, ...)
  ctrl = setdiff(unique(d$unit), treated)
  pl = t(sapply(ctrl, function(j) {
    r = did_one(d[d$unit != treated, ], y, j, w, ...)
    c(post = r$post, rmse_pre = r$rmse_pre)
  }))
  p = (1 + sum(abs(pl[, "post"]) >= abs(est$post))) / (1 + nrow(pl))
  z = est$post / est$rmse_pre
  zp = pl[, "post"] / pl[, "rmse_pre"]
  p_std = (1 + sum(abs(zp) >= abs(z))) / (1 + nrow(pl))
  list(est = est, placebo = pl, p = p, p_std = p_std)
}

# weighted least squares with standard errors clustered by group (CR1, as in Stata)
ols_cl = function(formula, data, w, cl) {
  w = as.numeric(w)
  data$wt_ = w
  m = lm(formula, data = data, weights = wt_)
  X = model.matrix(m)
  keep = !is.na(coef(m))
  X = X[, keep, drop = FALSE]
  u = resid(m) * w
  A = solve(crossprod(X * sqrt(w)))
  S = rowsum(X * u, cl)
  G = nrow(S)
  N = nrow(X)
  K = ncol(X)
  V = G / (G - 1) * (N - 1) / (N - K) * A %*% crossprod(S) %*% A
  dimnames(V) = list(colnames(X), colnames(X))
  list(b = coef(m)[keep], se = sqrt(diag(V)), V = V, G = G)
}

# average of several coefficients and its clustered standard error
avg_coef = function(r, nm) {
  a = rep(1 / length(nm), length(nm))
  c(b = sum(a * r$b[nm]), se = sqrt(drop(t(a) %*% r$V[nm, nm] %*% a)))
}
