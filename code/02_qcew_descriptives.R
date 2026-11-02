# STAT 5200 project. QCEW first look at California's $20 fast-food minimum wage. Run from the
# project folder. 722513 = limited-service (fast-food), 722511 = full-service restaurants
files = list.files("data/raw/qcew", full.names = TRUE)
raw = do.call(rbind, lapply(files, read.csv, colClasses = c(area_fips = "character")))

# private sector rows for the 50 states and DC
st = subset(raw, own_code == 5 & agglvl_code == 58 &
              !substr(area_fips, 1, 2) %in% c("72", "78"))
st$emp = (st$month1_emplvl + st$month2_emplvl + st$month3_emplvl) / 3
st$time = st$year + (st$qtr - 1) / 4
st$ca = st$area_fips == "06000"
cat("States per industry and quarter:", unique(table(st$industry_code, st$time)), "\n")
cat("Quarters:", min(st$time), "to", max(st$time), "\n\n")

# California and the other 50 areas added up, by industry and quarter
agg = aggregate(cbind(emp, qtrly_estabs, total_qtrly_wages) ~ industry_code + time + ca,
                data = st, FUN = sum)
agg$wkly_wage = agg$total_qtrly_wages / agg$emp / 13
get = function(ind, t, is_ca, v) agg[agg$industry_code == ind & agg$time == t & agg$ca == is_ca, v]

# one year before (2023Q2) and one year after (2025Q2) the April 2024 increase
pre = 2023.25
post = 2025.25
row = function(ind, v) {
  a = sapply(c(TRUE, FALSE), function(x) get(ind, pre, x, v))
  b = sapply(c(TRUE, FALSE), function(x) get(ind, post, x, v))
  c(CA_2023Q2 = round(a[1]), CA_2025Q2 = round(b[1]), CA_pct = round(100 * (b[1] / a[1] - 1), 1),
    US_2023Q2 = round(a[2]), US_2025Q2 = round(b[2]), US_pct = round(100 * (b[2] / a[2] - 1), 1))
}
tab = rbind(
  "Fast-food employment" = row(722513, "emp"),
  "Fast-food weekly wage" = row(722513, "wkly_wage"),
  "Fast-food establishments" = row(722513, "qtrly_estabs"),
  "Full-service employment" = row(722511, "emp"),
  "Full-service weekly wage" = row(722511, "wkly_wage"))
cat("California versus the other states (US = 49 states plus DC):\n")
print(tab)

# simple difference in differences and triple difference in log employment
dlog = function(ind, is_ca) log(get(ind, post, is_ca, "emp")) - log(get(ind, pre, is_ca, "emp"))
did_ls = dlog(722513, TRUE) - dlog(722513, FALSE)
did_fs = dlog(722511, TRUE) - dlog(722511, FALSE)
cat("\nDiD in log employment x 100, fast food:", round(100 * did_ls, 2), "\n")
cat("DiD in log employment x 100, full service:", round(100 * did_fs, 2), "\n")
cat("Triple difference x 100:", round(100 * (did_ls - did_fs), 2), "\n")
wg = function(is_ca) log(get(722513, post, is_ca, "wkly_wage") /
                         get(722513, pre, is_ca, "wkly_wage"))
cat("DiD in log fast-food weekly wage x 100:", round(100 * (wg(TRUE) - wg(FALSE)), 2), "\n")
# how many California counties report fast-food data without suppression
cty = subset(raw, own_code == 5 & agglvl_code == 78 & industry_code == 722513 &
               substr(area_fips, 1, 2) == "06" & year == 2025 & qtr == 2)
cat("\nCalifornia counties with fast-food data in 2025Q2:",
    sum(cty$disclosure_code == ""), "of", nrow(cty), "\n")

# fast-food employment index, 2023Q4 = 100
idx = subset(agg, industry_code == 722513)
idx$index = 100 * idx$emp / ave(ifelse(idx$time == 2023.75, idx$emp, NA), idx$ca,
                                 FUN = function(z) max(z, na.rm = TRUE))
pdf("output/fastfood_index.pdf", width = 7, height = 3.6)
par(mar = c(4, 4.5, 1, 1))
plot(index ~ time, data = subset(idx, ca), type = "b", pch = 19, ylim = range(idx$index),
     xlab = "Quarter", ylab = "Employment index (2023Q4 = 100)")
lines(index ~ time, data = subset(idx, !ca), type = "b", pch = 1, lty = 2)
abline(v = 2024.125, col = "gray40")   # April 1, 2024
legend("bottomright", c("California", "Other states"), pch = c(19, 1), lty = 1:2, bty = "n")
invisible(dev.off())
