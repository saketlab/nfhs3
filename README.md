# nfhs3 <img src="man/figures/logo.png" align="right" height="139" alt="nfhs3 logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/saketlab/nfhs3/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/saketlab/nfhs3/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://img.shields.io/badge/docs-nfhs3.saketlab.org-blue)](https://nfhs3.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

nfhs3 is an R package for analysis of the unit-level data of the third
[National Family Health Survey](https://dhsprogram.com/methodology/survey/survey-display-264.cfm)
of India (NFHS-3, 2005-06). The survey covers all 29 states. The sample does not represent districts.
The package finds variables, decodes value labels, sets up the survey design,
reproduces the official NFHS-3 Fact Sheet, and maps results by state. Builds and
analyses run on a laptop with 8 GB of RAM.

NFHS-3 stores the cluster (PSU) of a woman in `s021`, not `v021`, and of a man in
`sm021`. `nfhs3_svydesign()` uses the correct column.

## Installation

```r
# install.packages("pak")
pak::pak("saketlab/nfhs3")
```

## Get the data

The DHS Program gives NFHS-3 only to registered users. Register at the
[DHS Program](https://dhsprogram.com/data/dataset_admin/login_main.cfm) and
request the India 2005-06 datasets. Then download and build in one step:

```r
library(nfhs3)

# One time: save the DHS login. nfhs1 to nfhs5 share it
setup_dhsrc()

# Download the Stata files, then build the Parquet files and labels.duckdb
nfhs3_setup("~/data/nfhs3_dta", "~/data/nfhs3")

# Or build from Stata files that you already have
nfhs3_build(dta_root = "~/data/NFHS3", output_dir = "~/data/nfhs3")

# Show what is built
nfhs3_status("~/data/nfhs3")
```

The questionnaires and the fact sheet need no login:

```r
nfhs3_download_questionnaires("~/docs/nfhs3")
nfhs3_download_factsheet("~/docs/nfhs3")
```

## Quickstart

Women with secondary or higher education by state, with survey weights, 95%
confidence intervals and a map:

```r
library(nfhs3)
library(dplyr)

con <- nfhs3_connect("~/data/nfhs3")

options(survey.lonely.psu = "adjust")
design <- nfhs3_domain(con, "education") |>
  collect() |>
  mutate(secondary_plus = as.integer(v106 >= 2)) |>
  nfhs3_svydesign()

by_state <- nfhs3_svyby(design, ~secondary_plus, ~v024) |>
  nfhs3_decode(con, v024, table = "individual")

nfhs3_plot_ranked_bar(by_state, secondary_plus) + scale_y_percent()
nfhs3_plot_map(by_state, secondary_plus, name = "% secondary+")

nfhs3_disconnect(con)
```

## Find variables and indicators

```r
nfhs3_find(con, "education")                       # variable names and labels
nfhs3_find(con, "eduction", fuzzy = TRUE)          # accepts misspellings
nfhs3_questions("drinking water")                  # full questionnaire wording
nfhs3_domain_info()                                # ready-made sets of variables
nfhs3_factsheet_indicators(search = "stunting")    # fact sheet indicators
nfhs3_explain("stunting")                          # definition of an indicator
```

## Command line

Install the `nfhs3` command one time from R. The directory must be on your `PATH`:

```r
nfhs3::nfhs3_install_cli("~/.local/bin")
```

```bash
# Search. These commands need no microdata
nfhs3 indicators stuntng --fuzzy
nfhs3 explain stunting
nfhs3 questions "drinking water" --limit 5

# Download and build
nfhs3 setup ~/data/nfhs3_dta ~/data/nfhs3
nfhs3 status

# Estimate from ~/data/nfhs3, $NFHS3_DATA_DIR or --data-dir
nfhs3 estimate stunting --sort desc --top 10
nfhs3 fertility --by state --tfr-only --sort desc --top 10
nfhs3 mortality --by residence --measure IMR,U5MR

# Export to CSV, TSV, JSON, Parquet or DuckDB
nfhs3 estimate stunting --out stunting_states.csv
```

`nfhs3 help` gives all commands and options.

## Other rounds and surveys

[bharatverse](https://bharatverse.saketlab.org) joins nfhs3 with `nfhs1`, `nfhs2`, `nfhs4` and `nfhs5`,
the Longitudinal Ageing Study in India and the National Sample Surveys. It tells you which
indicators are comparable. It also pools the NFHS rounds on common state borders:

```r
library(bharatverse)

cons <- connect_nfhs(base_dir = "~/data")
compare_nfhs(cons, indicators = "stunting")

pooled <- pool_nfhs(cons, "nutrition", era = "nfhs1")
nfhs3_svyby(nfhs3_svydesign(pooled), ~stunted, ~round)
disconnect_nfhs(cons)
```

## Memory

- **Queries (`nfhs3_connect()`)** run lazily in DuckDB with
  `memory_limit = "1GB"` and spill to `temp_directory`.
- **Builds (`nfhs3_build()`)** read the Stata files in chunks
  (`chunk_bytes = 1e9`) and stop if the estimate exceeds `max_memory = "6GB"`.

## Learn more

- `vignette("getting-started")`: the sample design and survey weights.
- `vignette("data-preparation")`: download and build the data.
- `vignette("reproducing-factsheets")`: reproduce the official fact sheet.
