# STAT 5200: minimum wages and fast-food jobs

Nitin Lodha, University of Pennsylvania, Fall 2026

This repository has two parts.

1. **Replication.** A full replication of Card and Krueger (1994), "Minimum Wages and
   Employment: A Case Study of the Fast-Food Industry in New Jersey and Pennsylvania,"
   *American Economic Review* 84 (4): 772-793.
2. **Project.** Did California's $20 fast-food minimum wage (April 1, 2024) cost jobs? It uses
   public BLS data with difference in differences, synthetic control and a triple difference.

## Folder layout

```
code/replication/      replication scripts, run 00_run_all.R
code/                  first look at the project data (01 and 02)
data/raw/              raw data exactly as downloaded, never edited
data/clean/            cleaned data made by the scripts
results/tables/        replication tables as CSV and LaTeX
results/figures/       replication figures
output/                output of the project first look scripts
presentation/          slides and speaker script for the replication presentation
```

Paths use the `here` package, so the code runs on any computer as long as R is opened in this
folder.

## Data

- `data/raw/public.dat` is the Card and Krueger survey from David Card's website
  (https://davidcard.berkeley.edu/data_sets/njmin.zip). `codebook` describes every column and
  `survey1.nj` and `survey2.nj` are the two questionnaires.
- `data/raw/qcew/` has the BLS Quarterly Census of Employment and Wages for every quarter from
  2019Q1 to 2026Q1 for limited-service (722513) and full-service (722511) restaurants, from
  `https://data.bls.gov/cew/data/api/YEAR/QTR/industry/INDUSTRY.csv`.

## How to run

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

## How well it replicates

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

### What does not match and why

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

## Choices that matter

- Full-time equivalent employment is full-timers plus managers plus half of the part-timers.
- Six stores that closed for good count as zero employment in wave 2 and have a proportional
  change of -1. Four temporarily closed stores are missing unless a row says otherwise.
- The wage gap is (5.05 - W1) / W1 for New Jersey stores paying under $5.05 and 0 otherwise.

## Software

R 4.6.1 with `here`. All models use base R `lm`. Robust and clustered standard errors are
computed by hand in `code/replication/functions.R`. Package versions are saved in
`results/session_info.txt`.
