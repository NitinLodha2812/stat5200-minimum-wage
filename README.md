# STAT 5200: California's $20 fast-food minimum wage

Nitin Lodha, University of Pennsylvania, Fall 2026

Did California's $20 minimum wage for fast-food chains (April 1, 2024) cost jobs? And how much
does the answer depend on the comparison group? This repository has the code, data and report for
my STAT 5200 final project. It also has my earlier replication of Card and Krueger (1994).

The report is `report/final_report.pdf`.

## Main findings

- Fast-food weekly wages rose about 5.5 to 7.7 percent more in California than in other states
  (permutation p about 0.04 to 0.06).
- Against the other states fast-food employment fell about 2.9 percent with flat pre-trends. But
  8 of the 50 placebo states moved at least as much (p = 0.18).
- California's full-service restaurants (not covered by the law) fell just as much. So the
  triple difference is about zero (+0.35 with p = 0.94).
- Inside California the low-wage counties where the law bit hardest saw much larger wage gains.
  Their fast-food employment also fell more. But it was already falling before the law.

## Folder layout

```
code/project/          final project scripts, run 00_run_all.R
code/replication/      Card and Krueger (1994) replication, run 00_run_all.R
code/                  first look at the project data for the HW4 proposal (01 and 02)
data/raw/              raw data exactly as downloaded, never edited
data/clean/            cleaned data made by the scripts
results/project/       final project tables (CSV and LaTeX), figures, run log and session info
results/tables/        replication tables
results/figures/       replication figures
output/                output of the HW4 first look scripts
report/                final project report (LaTeX source and PDF)
presentation/          slides for the Card and Krueger replication
```

Paths use the `here` package. So the code runs on any computer as long as R is opened in this
folder (the `.here` file marks the project root).

## Data

- `data/raw/qcew/` has the BLS Quarterly Census of Employment and Wages for every quarter from
  2019Q1 to 2026Q1 for limited-service (NAICS 722513) and full-service (NAICS 722511)
  restaurants. Each file is one quarter and one industry with every state and county, from
  `https://data.bls.gov/cew/data/api/YEAR/QTR/industry/INDUSTRY.csv`. BLS revises recent
  quarters. So a fresh download can differ slightly. These files were downloaded on
  October 26, 2026.
- `data/raw/public.dat` is the Card and Krueger survey from David Card's website
  (https://davidcard.berkeley.edu/data_sets/njmin.zip). `codebook` describes every column and
  `survey1.nj` and `survey2.nj` are the two questionnaires.

## How to run the final project

```
Rscript code/project/00_run_all.R
```

This takes a few seconds. It rebuilds every table and figure from the raw files, writes the console
output to `results/project/run_log.txt` and package versions to `results/project/session_info.txt`.
Then compile `report/final_report.tex` with pdflatex (twice).

| Script | What it does | Output |
|---|---|---|
| `functions.R` | settings (policy dates, state lists) and helpers: seasonal adjustment, one-treated-unit DiD, permutation inference, clustered standard errors | |
| `01_build_panel.R` | state by quarter and California county by quarter panels from the raw files | `data/clean/qcew_state_quarter.csv`, `data/clean/qcew_ca_county_quarter.csv` |
| `02_descriptives.R` | levels and changes, California against other states | Table 1, Figure 1 |
| `03_event_study.R` | difference in differences, event studies, triple difference, placebo states | Table 2, Figures 2 and 3, `data/clean/state_panel_analysis.csv` |
| `04_synthetic_control.R` | synthetic California with two fitting windows and placebo inference | Table 3, Figure 4 |
| `05_county_bite.R` | within-California design using the county wage bite, clustered by county | Table 4, Figure 5 |
| `06_robustness.R` | one change at a time to the main specification, plus a placebo date | Table 5 |
| `07_latex_tables.R` | LaTeX versions of Tables 1 to 5 used by the report | `results/project/tables/*.tex` |

### Choices that matter

- Outcomes are logs times 100. Each state's (or county's) quarter-of-year pattern is removed using
  2019 and 2022Q1 to 2023Q3. The pandemic years are left out.
- The base quarter is 2023Q3, the last quarter before AB 1228 was signed (September 28, 2023).
  2023Q4 and 2024Q1 are an anticipation period and 2024Q2 to 2026Q1 is the post period.
- States are weighted by their 2023Q3 fast-food employment.
- California is the only treated state. So inference gives the treatment to each of the other
  50 states in turn (placebo-in-space permutation). A studentized version divides each estimate
  by the state's pre-period fit error because small states are much noisier.
- The county bite is how far a county's 2023 fast-food weekly wage sat below the state average
  in units of 10 percent. 46 counties have complete data and hold 99 percent of the state's
  fast-food jobs.

## Card and Krueger (1994) replication

A full replication of Card and Krueger (1994), "Minimum Wages and Employment: A Case Study of the
Fast-Food Industry in New Jersey and Pennsylvania," *American Economic Review* 84 (4): 772-793.

```
Rscript code/replication/00_run_all.R        # every replication table and figure
Rscript code/01_descriptives.R               # project proposal check of Card and Krueger
Rscript code/02_qcew_descriptives.R          # project first look at the QCEW data
```

To rebuild the slides, compile `presentation/slides.tex` with pdflatex after running the
replication.

| Script | What it makes |
|---|---|
| `01_clean_data.R` | `data/clean/ck_clean.csv` with every variable used below |
| `02_table2_figure1.R` | Table 2 means and Figure 1 wage distributions |
| `03_table3.R` | Table 3 difference in differences of mean FTE employment |
| `04_table4.R` | Table 4 regressions for the change in FTE employment |
| `05_table5.R` | Table 5 specification tests |
| `06_table6.R` | Table 6 other outcomes |
| `07_table7.R` | Table 7 meal prices |
| `08_figures.R` | difference in differences picture and the scorecard plot |
| `09_latex_tables.R` | LaTeX tables used in the slides |

Each table CSV lists the published value next to my replicated value.

### How well it replicates

| Table | Estimates | Match | Within |
|---|---|---|---|
| Table 2 means | 40 | 34 | 0.05 |
| Table 3 difference in differences | 40 | 40 | 0.01 |
| Table 4 regressions | 5 | 4 | 0.01 |
| Table 5 specification tests | 36 | 32 | 0.05 |
| Table 6 other outcomes | 60 | 45 | 0.05 |
| Table 7 prices | 5 | 5 | 0.005 |

The main result replicates. The New Jersey dummy is 2.33 (standard error 1.19) on 357 stores,
exactly as in the paper.

#### What does not match and why

- **Table 2.** The shares of stores paying exactly $4.25 or $5.05 are off by 2 to 4 points. All
  other means match. The public file may differ a little from the authors' file.
- **Table 3.** All estimates match. Row 3 standard errors are clustered by store and come out
  slightly smaller than published. The other rows match exactly.
- **Table 4.** Model (v) with region dummies gives 11.98 (7.42) versus 11.91 (7.39). The regions
  are coded as in the paper and other codings move further away.
- **Table 5.** Row 2 gives 2.03 for the New Jersey dummy versus 2.20. The proportional wage gap
  models in rows 3 to 5 are about 0.11 higher than published with the paper's own definition
  (change divided by the average of the two waves). The interview week controls in row 7 match
  once interviews are grouped in 7 day blocks from November 5. Rows 10 and 11 need zip codes,
  which the public file does not include.
- **Table 6.** The mean changes and the New Jersey dummy column match. The wage gap columns do
  not, and no sample choice I tried reproduces them. They are very noisy and only one of my 20
  wage gap estimates (the full-time share) is significant at 5 percent.
- **Table 7.** Everything matches within 0.003 on 317 stores versus 315 in the paper.

#### Replication choices that matter

- Full-time equivalent employment is full-timers plus managers plus half of the part-timers.
- Six stores that closed for good count as zero employment in wave 2 and have a proportional
  change of -1. Four temporarily closed stores are missing unless a row says otherwise.
- The wage gap is (5.05 - W1) / W1 for New Jersey stores paying under $5.05 and 0 otherwise.

## Software

R 4.6.1 with `here` and `quadprog` (for the synthetic control). All models use base R `lm`.
Robust and clustered standard errors are computed by hand for the project in
`code/project/functions.R` and for the replication in `code/replication/functions.R`.
Package versions are saved in `results/project/session_info.txt` and `results/session_info.txt`.
