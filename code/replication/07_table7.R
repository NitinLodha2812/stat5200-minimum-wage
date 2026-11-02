# Table 7. reduced-form models for the change in the log price of a full meal

source(here::here("code", "replication", "functions.R"))
d = read_clean()

# stores with valid prices, wages and employment in both waves
s = subset(d, !is.na(price) & !is.na(price2) & !is.na(wage_st) & !is.na(wage_st2) &
              !is.na(fte) & !is.na(fte2))
s$dlp = log(s$price2) - log(s$price)

models = list(lm(dlp ~ nj, data = s),
              lm(dlp ~ nj + factor(chain) + co_owned, data = s),
              lm(dlp ~ gap, data = s),
              lm(dlp ~ gap + factor(chain) + co_owned, data = s),
              lm(dlp ~ gap + factor(chain) + co_owned + factor(region), data = s))
key = c("nj", "nj", "gap", "gap", "gap")
pub_est = c(0.033, 0.037, 0.077, 0.146, 0.063)
pub_se = c(0.014, 0.014, 0.075, 0.074, 0.089)
pub_ser = c(0.101, 0.097, 0.102, 0.098, 0.097)

table7 = do.call(rbind, lapply(1:5, function(i) {
  b = coef_se(models[[i]], key[i])
  data.frame(model = c("(i)", "(ii)", "(iii)", "(iv)", "(v)")[i],
             variable = ifelse(key[i] == "nj", "New Jersey dummy", "Initial wage gap"),
             published = pub_est[i], replicated = round(b[["est"]], 3),
             published_se = pub_se[i], replicated_se = round(b[["se"]], 3),
             published_ser = pub_ser[i], replicated_ser = round(summary(models[[i]])$sigma, 3))
}))
save_table(table7, "table7_prices")
cat("Sample:", nrow(s), "stores (published 315). Mean and sd of the change in log price:",
    round(mean(s$dlp), 4), round(sd(s$dlp), 4), "(published 0.0173 and 0.1017)\n\n")
print(table7, row.names = FALSE)
