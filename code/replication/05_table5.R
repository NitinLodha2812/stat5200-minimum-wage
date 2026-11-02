# Table 5. specification tests of the reduced-form employment models
# every model controls for chain and company ownership

source(here::here("code", "replication", "functions.R"))
d = read_clean()
base = !is.na(d$fte) & !is.na(d$fte2) & !is.na(d$wage_st) & (!is.na(d$wage_st2) | d$closed == 1)

# change and proportional change for a given employment measure. as in the paper the
# proportional change divides by the average of the two waves and is -1 for a closed store
outcomes = function(dat, m) {
  before = dat[[m]]
  after = dat[[paste0(m, "2")]]
  list(change = after - before,
       prop = ifelse(dat$closed == 1, -1, (after - before) / ((before + after) / 2)))
}

# runs the four models of one row. rows that drop a model pass skip
run_row = function(keep, m = "fte", extra = "", w = NULL, skip = c(), gap = "gap", dat = d) {
  y = outcomes(dat, m)
  s = dat[keep, ]
  s$change = y$change[keep]
  s$prop = y$prop[keep]
  s$gapvar = s[[gap]]
  s$w = if (is.null(w)) 1 else w[keep]
  f = function(lhs, rhs) as.formula(paste(lhs, "~", rhs, "+ factor(chain) + co_owned", extra))
  spec = list(c("change", "nj"), c("change", "gapvar"), c("prop", "nj"), c("prop", "gapvar"))
  do.call(rbind, lapply(1:4, function(j) {
    if (j %in% skip) return(c(est = NA, se = NA))
    fit = lm(f(spec[[j]][1], spec[[j]][2]), data = s, weights = s$w)
    coef_se(fit, spec[[j]][2])
  }))
}

# row 2 treats the four temporarily closed stores as closed for good
tc = d$temp_closed == 1
d_tc = d
d_tc$fte2[tc] = 0
d_tc$closed[tc] = 1
row2_keep = base | (tc & !is.na(d$fte) & !is.na(d$wage_st))

rows = list(
  "1. Base specification" = run_row(base),
  "2. Temporarily closed stores as closed" = run_row(row2_keep, dat = d_tc),
  "3. Exclude managers from employment" = run_row(base, "fte_nomgr"),
  "4. Part-time = 0.4 x full-time" = run_row(base, "fte_pt40"),
  "5. Part-time = 0.6 x full-time" = run_row(base, "fte_pt60"),
  "6. Exclude NJ shore stores" = run_row(base & d$shore == 0),
  "7. Controls for wave 2 interview week" = run_row(base, extra = "+ factor(week2)"),
  "8. Exclude stores called more than twice" = run_row(base & d$ncalls <= 2),
  "9. Weight by initial employment" = run_row(base, w = d$fte, skip = 1:2),
  "12. Pennsylvania stores only" = run_row(base & d$nj == 0, skip = c(1, 3), gap = "gap_pa"))

pub = list(c(2.30, 14.92, 0.05, 0.34), c(2.20, 14.42, 0.04, 0.34), c(2.34, 14.69, 0.05, 0.28),
           c(2.34, 15.23, 0.06, 0.30), c(2.27, 14.60, 0.04, 0.17), c(2.58, 16.88, 0.06, 0.42),
           c(2.27, 15.79, 0.05, 0.40), c(2.41, 14.08, 0.05, 0.31), c(NA, NA, 0.13, 0.81),
           c(NA, -0.30, NA, -0.33))
pub_se = list(c(1.19, 6.21, 0.05, 0.26), c(1.21, 6.31, 0.05, 0.27), c(1.17, 6.05, 0.07, 0.34),
              c(1.20, 6.23, 0.06, 0.33), c(1.21, 6.26, 0.06, 0.29), c(1.19, 6.36, 0.05, 0.27),
              c(1.20, 6.24, 0.05, 0.26), c(1.28, 7.11, 0.05, 0.29), c(NA, NA, 0.05, 0.26),
              c(NA, 22.00, NA, 0.74))
columns = c("Change: NJ dummy", "Change: wage gap", "Proportional: NJ dummy", "Proportional: wage gap")

table5 = do.call(rbind, lapply(seq_along(rows), function(i) do.call(rbind, lapply(1:4, function(j) {
  cmp("Table 5", names(rows)[i], columns[j], pub[[i]][j], rows[[i]][j, "est"], pub_se[[i]][j], rows[[i]][j, "se"])
}))))
table5 = table5[!(is.na(table5$published) & is.na(table5$replicated)), ]
save_table(table5, "table5_robustness")
print(table5[, c("row", "column", "published", "replicated", "published_se", "replicated_se")], row.names = FALSE)
cat("\nRows 10 and 11 (stores around Newark and Camden) need zip codes, which are not in the public data.\n")
