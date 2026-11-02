# STAT 5200 project. Descriptive statistics for the Card and Krueger (1994) data
# run from the project folder

cols = c("sheet", "chain", "co_owned", "state", "southj", "centralj", "northj",
         "pa1", "pa2", "shore", "ncalls", "empft", "emppt", "nmgrs", "wage_st",
         "inctime", "firstinc", "bonus", "pctaff", "meals", "open", "hrsopen",
         "psoda", "pfry", "pentree", "nregs", "nregs11", "type2", "status2",
         "date2", "ncalls2", "empft2", "emppt2", "nmgrs2", "wage_st2", "inctime2",
         "firstin2", "special2", "meals2", "open2r", "hrsopen2", "psoda2",
         "pfry2", "pentree2", "nregs2", "nregs112")
d = read.table("data/raw/public.dat", col.names = cols, na.strings = ".")

# full time equivalent employment as in the paper
d$fte = d$empft + d$nmgrs + 0.5 * d$emppt
d$fte2 = d$empft2 + d$nmgrs2 + 0.5 * d$emppt2
# stores that closed for good count as zero employment in wave 2
d$fte2[d$status2 == 3] = 0
d$nj = factor(d$state, labels = c("PA", "NJ"))

cat("Stores by state:\n")
print(table(d$nj))

stat = function(v) sapply(split(v, d$nj), function(z)
  sprintf("%.2f (%.2f)", mean(z, na.rm = TRUE), sd(z, na.rm = TRUE)))
tab = rbind(
  "FTE employment, Feb 1992" = stat(d$fte),
  "FTE employment, Nov 1992" = stat(d$fte2),
  "Starting wage, Feb 1992" = stat(d$wage_st),
  "Starting wage, Nov 1992" = stat(d$wage_st2),
  "Price of meal, Feb 1992" = stat(d$psoda + d$pfry + d$pentree),
  "Hours open, Feb 1992" = stat(d$hrsopen))
cat("\nMean (standard deviation) by state:\n")
print(noquote(tab))

# simple difference in differences of mean FTE employment
m = sapply(split(d, d$nj), function(z) c(before = mean(z$fte, na.rm = TRUE),
                                          after = mean(z$fte2, na.rm = TRUE)))
cat("\nMean FTE employment:\n")
print(round(m, 2))
did = (m["after", "NJ"] - m["before", "NJ"]) - (m["after", "PA"] - m["before", "PA"])
cat("\nDifference in differences =", round(did, 2), "\n")

# first look at Table 4 of the paper. stores with employment and wages in both waves
# closed stores have no wave 2 wage but stay in with zero employment
s = subset(d, !is.na(fte) & !is.na(fte2) & !is.na(wage_st) &
           (!is.na(wage_st2) | status2 == 3))
s$dfte = s$fte2 - s$fte
fit1 = lm(dfte ~ state, data = s)
fit2 = lm(dfte ~ state + factor(chain) + co_owned, data = s)
cat("\nTable 4 check with", nrow(s), "stores\n")
print(round(rbind(no_controls = summary(fit1)$coef["state", 1:2],
                  chain_and_ownership = summary(fit2)$coef["state", 1:2]), 2))
