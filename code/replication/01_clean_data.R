# Read the raw Card and Krueger survey and build every variable used in the replication

source(here::here("code", "replication", "functions.R"))

cols = c("sheet", "chain", "co_owned", "state", "southj", "centralj", "northj",
         "pa1", "pa2", "shore", "ncalls", "empft", "emppt", "nmgrs", "wage_st",
         "inctime", "firstinc", "bonus", "pctaff", "meals", "open", "hrsopen",
         "psoda", "pfry", "pentree", "nregs", "nregs11", "type2", "status2",
         "date2", "ncalls2", "empft2", "emppt2", "nmgrs2", "wage_st2", "inctime2",
         "firstin2", "special2", "meals2", "open2r", "hrsopen2", "psoda2",
         "pfry2", "pentree2", "nregs2", "nregs112")
d = read.table(here("data", "raw", "public.dat"), col.names = cols, na.strings = ".")
d$nj = d$state

# store status in wave 2. status 3 is closed for good and 2, 4 and 5 are temporarily closed
d$closed = as.integer(d$status2 == 3)
d$temp_closed = as.integer(d$status2 %in% c(2, 4, 5))

# full time equivalent employment with part-time workers counted as weight times a full-timer
fte_measure = function(ft, pt, mgr, weight = 0.5, managers = TRUE) ft + weight * pt + if (managers) mgr else 0
add_fte = function(name, ...) {
  d[[name]] <<- fte_measure(d$empft, d$emppt, d$nmgrs, ...)
  d[[paste0(name, "2")]] <<- fte_measure(d$empft2, d$emppt2, d$nmgrs2, ...)
  d[[paste0(name, "2")]][d$closed == 1] <<- 0
}
add_fte("fte")                                  # the paper's main measure
add_fte("fte_nomgr", managers = FALSE)          # Table 5 row 3
add_fte("fte_pt40", weight = 0.4)               # Table 5 row 4
add_fte("fte_pt60", weight = 0.6)               # Table 5 row 5

# change and proportional change in employment. a closed store has a proportional change of -1
d$dfte = d$fte2 - d$fte
d$pfte = ifelse(d$closed == 1, -1, d$dfte / ((d$fte + d$fte2) / 2))

# starting wage groups inside New Jersey and the wage gap
d$wage_group = ifelse(d$nj == 0, "PA",
               ifelse(d$wage_st == 4.25, "low",
               ifelse(d$wage_st < 5.00, "mid", "high")))
d$gap = ifelse(d$nj == 0, 0, ifelse(d$wage_st >= 5.05, 0, (5.05 - d$wage_st) / d$wage_st))
# for Table 5 row 12 the gap is defined for Pennsylvania stores instead
d$gap_pa = ifelse(d$wage_st >= 5.05, 0, (5.05 - d$wage_st) / d$wage_st)

# region of the store (three in New Jersey and two in Pennsylvania)
d$region = ifelse(d$southj == 1, "south_nj", ifelse(d$centralj == 1, "central_nj",
           ifelse(d$northj == 1, "north_nj", ifelse(d$pa1 == 1, "pa_philly", "pa_easton"))))

# price of a full meal (soda, fries and a main course)
d$price = d$psoda + d$pfry + d$pentree
d$price2 = d$psoda2 + d$pfry2 + d$pentree2

# other outcomes used in Tables 2 and 6
d$pct_ft = 100 * d$empft / d$fte
d$pct_ft2 = 100 * d$empft2 / d$fte2
d$slope = 100 * d$firstinc / d$wage_st / d$inctime
d$slope2 = 100 * d$firstin2 / d$wage_st2 / d$inctime2

# week of the wave 2 interview in 7 day blocks from November 5, with the last block open
# ended. this gives four groups and so the three week dummies in Table 5 row 7.
# date2 is MMDDYY and one store has year 91 by mistake
md = sprintf("%06d", d$date2)
date = as.Date(paste0("1992-", substr(md, 1, 2), "-", substr(md, 3, 4)))
d$week2 = paste0("week", pmin(as.numeric(date - as.Date("1992-11-05")) %/% 7, 3) + 1)

write.csv(d, here("data", "clean", "ck_clean.csv"), row.names = FALSE)
cat("Stores:", nrow(d), " New Jersey:", sum(d$nj), " Pennsylvania:", sum(1 - d$nj), "\n")
cat("Wage groups in New Jersey:\n")
print(table(d$wage_group[d$nj == 1]))
cat("Wave 2 interview week:\n")
print(table(d$week2, useNA = "ifany"))
