# Build the state by quarter panel and the California county by quarter panel from the raw QCEW files
# 722513 = limited-service (fast-food) restaurants, 722511 = full-service restaurants

source(here::here("code", "project", "functions.R"))

files = list.files(here("data", "raw", "qcew"), pattern = "\\.csv$", full.names = TRUE)
raw = do.call(rbind, lapply(files, read.csv, colClasses = c(area_fips = "character")))
raw = subset(raw, own_code == 5)   # private sector
raw$emp = (raw$month1_emplvl + raw$month2_emplvl + raw$month3_emplvl) / 3
raw$t = raw$year + (raw$qtr - 1) / 4
raw$industry = industries[as.character(raw$industry_code)]
keep = c("area_fips", "industry", "year", "qtr", "t", "emp", "qtrly_estabs", "total_qtrly_wages",
         "avg_wkly_wage", "disclosure_code")

# 50 states and DC (agglvl 58 is state by six-digit industry)
st = subset(raw, agglvl_code == 58 & !substr(area_fips, 1, 2) %in% c("72", "78"))[, keep]
st$state = substr(st$area_fips, 1, 2)
st$area_fips = NULL
names(st)[names(st) == "qtrly_estabs"] = "estabs"
names(st)[names(st) == "total_qtrly_wages"] = "wages"
names(st)[names(st) == "avg_wkly_wage"] = "wkly_wage"
st = st[order(st$industry, st$state, st$t), ]
cat("State panel:", nrow(st), "rows,", length(unique(st$state)), "areas (50 states and DC),",
    length(unique(st$t)), "quarters from", qlab(min(st$t)), "to", qlab(max(st$t)), "\n")
cat("Suppressed state rows:", sum(st$disclosure_code != ""), "\n")
write.csv(st, here("data", "clean", "qcew_state_quarter.csv"), row.names = FALSE)

# California counties (agglvl 78 is county by six-digit industry)
cty = subset(raw, agglvl_code == 78 & substr(area_fips, 1, 2) == ca & area_fips != "06999")[, keep]
names(cty)[names(cty) == "qtrly_estabs"] = "estabs"
names(cty)[names(cty) == "total_qtrly_wages"] = "wages"
names(cty)[names(cty) == "avg_wkly_wage"] = "wkly_wage"
cty$county = cty$area_fips
cty$area_fips = NULL
# suppressed cells are reported as zeros, so set them to missing
sup = cty$disclosure_code != ""
cty[sup, c("emp", "estabs", "wages", "wkly_wage")] = NA
cty = cty[order(cty$industry, cty$county, cty$t), ]
cat("California county panel:", nrow(cty), "rows,", length(unique(cty$county)), "counties,",
    sum(sup), "suppressed rows\n")
write.csv(cty, here("data", "clean", "qcew_ca_county_quarter.csv"), row.names = FALSE)
