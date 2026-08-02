# nfhs3

<!-- badges: start -->
<!-- badges: end -->

Query **NFHS-3** (National Family Health Survey, Round 3, 2005-06) unit-level
microdata in R via DuckDB and Parquet. Part of the
[indiastack](https://github.com/saketlab) family of survey packages, alongside
[`nfhs1`](https://nfhs1.saketlab.org), [`nfhs2`](https://nfhs2.saketlab.org),
[`nfhs4`](https://nfhs4.saketlab.org) and [`nfhs5`](https://nfhs5.saketlab.org).

## Installation

```r
# install.packages("pak")
pak::pak("saketlab/nfhs3")
```

## Data setup 

This is a one time for creating parquet files:

```r
library(nfhs3)
nfhs3_build(
  dta_root   = "/path/to/NFHS3",   # folder containing Births/, Individual/, ...
  output_dir = "~/data/nfhs3"
)
```


## Usage

```r
library(nfhs3)
library(dplyr)

options(nfhs3.data_dir = "~/data/nfhs3")
con <- nfhs3_connect()

# tables: births, children, couples, household,
#         household_member, individual, men
nfhs3_tables(con)
nfhs3_views(con)                  # mother_child, mother_birth, mother_couple,
                                  # hh_individual, hh_member

nfhs3_table(con, "individual") |>
  select(caseid, v024, v190, v457) |>
  collect()

nfhs3_find(con, "anemia")
nfhs3_domains()                   # nutrition, anemia, reproductive_health,
                                  # education, wealth, marriage, births
nfhs3_domain(con, "anemia")

nfhs3_disconnect(con)
```

## Full question wording

Recode variable labels are abbreviated (Stata caps them at 80 chars). 
We also bundle the NFHS-3 questionnaire instruments in the package itself:

```r
nfhs3_question_forms()                 # household / woman / man / biomarker (as available)
nfhs3_questions(form = "woman")        # all woman's-questionnaire questions
nfhs3_questions("drinking water")      # full wording + response codes for a topic
```

Each row gives `question_no`, `question_text`, and coded `response_options`. 
Question numbers are not a 1:1 key to recode `v###` codes, so search by topic.

## License

MIT (c) Saket Choudhary
