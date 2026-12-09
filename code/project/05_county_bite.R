# Within California: did counties where the $20 wage bit harder see larger wage gains and
# larger job losses? The bite is how far a county's 2023 fast-food weekly wage sat below the
# state average. Standard errors are clustered by county

source(here::here("code", "project", "functions.R"))

cty = read.csv(here("data", "clean", "qcew_ca_county_quarter.csv"), colClasses = c(county = "character"))
ff = cty[cty$industry == "fastfood" & cty$t >= 2019, ]
fs = cty[cty$industry == "fullservice" & cty$t >= 2019, ]
d = merge(ff[, c("county", "t", "emp", "wages", "wkly_wage")], fs[, c("county", "t", "emp")],
          by = c("county", "t"), suffixes = c("_ff", "_fs"))
# keep counties with fast-food and full-service data in every quarter from 2019Q1 to 2026Q1
ok = tapply(complete.cases(d), d$county, sum) == length(unique(d$t))
d = d[d$county %in% names(ok)[ok], ]
d = d[order(d$county, d$t), ]
d$unit = d$county
cat("Counties with complete data:", length(unique(d$unit)), "\n")

# bite: the 2023Q1 to 2023Q3 fast-food weekly wage, in units of 10 percent below the state average
b = d[d$t >= 2023 & d$t <= base_q, ]
w23 = tapply(b$wages, b$unit, sum) / tapply(b$emp_ff, b$unit, sum) / 13
e23 = tapply(b$emp_ff, b$unit, mean)
lw = log(w23)
bite = (weighted.mean(lw, e23) - lw) / 0.1
d$bite = as.numeric(bite[d$unit])
d$w = as.numeric(e23[d$unit])
cat("Bite range (10 percent units):", round(range(bite), 2), "  employment-weighted SD:",
    round(sqrt(weighted.mean((bite - weighted.mean(bite, e23))^2, e23)), 2), "\n")

for (v in c("emp_ff", "emp_fs", "wkly_wage")) d[[paste0("l_", v)]] = 100 * deseason(log(d[[v]]), d$t, d$unit)
d$l_gap = d$l_emp_ff - d$l_emp_fs
main = d[d$t >= first_q, ]
main$ant = main$bite * (main$t > base_q & main$t < start_q)
main$post = main$bite * (main$t >= start_q)

outcomes = c(l_wkly_wage = "Fast-food weekly wage", l_emp_ff = "Fast-food employment",
             l_emp_fs = "Full-service employment", l_gap = "Triple difference")

# one bite coefficient for each quarter after 2023Q3. Pre-period quarters get none, so a
# bite-specific linear trend (bite x quarter) is fit on the pre-period alone and projected forward
qs = sort(unique(main$t))
later = qs[qs > base_q]
for (q in later) main[[paste0("b", q)]] = main$bite * (main$t == q)
main$trend = main$bite * (main$t - base_q)
post_nm = paste0("b", later[later >= start_q])

tab4 = do.call(rbind, lapply(names(outcomes), function(v) {
  pooled = function(w) ols_cl(reformulate(c("factor(unit)", "factor(t)", "ant", "post"), v), main, w, main$unit)
  a = pooled(main$w)
  u = pooled(rep(1, nrow(main)))
  tr = ols_cl(reformulate(c("factor(unit)", "factor(t)", "trend", paste0("`b", later, "`")), v), main, main$w, main$unit)
  dt = avg_coef(tr, post_nm)
  data.frame(outcome = outcomes[[v]], spec = c("weighted", "unweighted", "weighted, pre-trend projected"),
             post = c(a$b["post"], u$b["post"], dt["b"]), se = c(a$se["post"], u$se["post"], dt["se"]),
             trend_per_year = c(NA, NA, tr$b["trend"]), counties = a$G)
}))
tab4$t_stat = tab4$post / tab4$se
save_table(tab4, "table4_county_bite")
cat("Table 4. Effect of a 10 percent lower 2023 fast-food wage (log points x 100), county clusters\n")
print(tab4, digits = 3, row.names = FALSE)
el = tab4$post[tab4$outcome == "Fast-food employment"] / tab4$post[tab4$outcome == "Fast-food weekly wage"]
cat("\nImplied own-wage elasticities (weighted, unweighted, pre-trend projected):", round(el, 2), "\n\n")

# event study: one bite coefficient per quarter, 2023Q3 left out
for (q in qs[qs < base_q]) main[[paste0("b", q)]] = main$bite * (main$t == q)
ev = do.call(rbind, lapply(c("l_wkly_wage", "l_emp_ff"), function(v) {
  r = ols_cl(reformulate(c("factor(unit)", "factor(t)", paste0("`b", setdiff(qs, base_q), "`")), v),
             main, main$w, main$unit)
  nm = paste0("b", setdiff(qs, base_q))
  data.frame(outcome = v, t = c(setdiff(qs, base_q), base_q), b = c(r$b[nm], 0), se = c(r$se[nm], 0))
}))
ev = ev[order(ev$outcome, ev$t), ]
save_table(ev, "county_event_study")

pdf(here("results", "project", "figures", "figure5_county_bite.pdf"), width = 8, height = 3.2)
par(mfrow = c(1, 2), mar = c(4, 4, 2, 0.5), mgp = c(2.3, 0.7, 0), cex.axis = 0.8)
for (v in c("l_wkly_wage", "l_emp_ff")) {
  p = ev[ev$outcome == v, ]
  lo = p$b - 1.96 * p$se
  hi = p$b + 1.96 * p$se
  plot(p$t, p$b, type = "n", ylim = range(c(lo, hi)), xlab = "Quarter",
       ylab = "Effect of 10% lower 2023 wage", main = outcomes[v], font.main = 1, cex.main = 0.95)
  i = p$se > 0
  arrows(p$t[i], lo[i], p$t[i], hi[i], angle = 90, code = 3, length = 0.02, col = "grey50")
  points(p$t, p$b, pch = 19, col = "#1f4e9c")
  abline(h = 0, col = "grey40")
  abline(v = c(base_q + 0.125, start_q - 0.125), lty = 3, col = "grey50")
}
invisible(dev.off())
