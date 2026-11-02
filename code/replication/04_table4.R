# Table 4. reduced-form models for the change in FTE employment

source(here::here("code", "replication", "functions.R"))
d = read_clean()

# stores with employment and starting wages in both waves. closed stores have no wave 2 wage
s = subset(d, !is.na(fte) & !is.na(fte2) & !is.na(wage_st) & (!is.na(wage_st2) | closed == 1))

m0 = lm(dfte ~ 1, data = s)
m1 = lm(dfte ~ nj, data = s)
m2 = lm(dfte ~ nj + factor(chain) + co_owned, data = s)
m3 = lm(dfte ~ gap, data = s)
m4 = lm(dfte ~ gap + factor(chain) + co_owned, data = s)
m5 = lm(dfte ~ gap + factor(chain) + co_owned + factor(region), data = s)
models = list(m1, m2, m3, m4, m5)
key = c("nj", "nj", "gap", "gap", "gap")
restricted = list(NULL, lm(dfte ~ nj, data = s), NULL, lm(dfte ~ gap, data = s), lm(dfte ~ gap, data = s))

pub_est = c(2.33, 2.30, 15.65, 14.92, 11.91)
pub_se = c(1.19, 1.20, 6.08, 6.21, 7.39)
pub_ser = c(8.79, 8.78, 8.76, 8.76, 8.75)
pub_p = c(NA, 0.34, NA, 0.44, 0.40)

table4 = do.call(rbind, lapply(1:5, function(i) {
  b = coef_se(models[[i]], key[i])
  data.frame(model = c("(i)", "(ii)", "(iii)", "(iv)", "(v)")[i],
             variable = ifelse(key[i] == "nj", "New Jersey dummy", "Initial wage gap"),
             published = pub_est[i], replicated = round(b[["est"]], 2),
             published_se = pub_se[i], replicated_se = round(b[["se"]], 2),
             robust_se = round(robust_se(models[[i]], key[i]), 2),
             published_ser = pub_ser[i], replicated_ser = round(summary(models[[i]])$sigma, 2),
             published_p_controls = pub_p[i],
             replicated_p_controls = if (is.null(restricted[[i]])) NA else
               round(controls_p(models[[i]], restricted[[i]]), 2))
}))
save_table(table4, "table4_regressions")
cat("Sample:", nrow(s), "stores. Mean and sd of the change in FTE:",
    round(mean(s$dfte), 3), round(sd(s$dfte), 3), "(published -0.237 and 8.825)\n\n")
print(table4, row.names = FALSE)
