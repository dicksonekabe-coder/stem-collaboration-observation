# Observing Collaboration in Online Chemistry Groups

Analysis code for **Paper 1** of the STEM Collaboration Project: the development
and validation of a structured observation protocol for student collaboration
in undergraduate chemistry study groups meeting on Zoom.

> Ekabe, D. E., \& Jerrell, C. Cassady (2026). \*Observing collaboration in
> online chemistry groups: Structure and reliability of a structured observation
> protocol\* \[Manuscript in preparation].

## Study at a glance

* **Setting:** undergraduate chemistry, Ball State University. Instructor-formed groups worked together on assigned problems over Zoom.
* **Instrument:** 13 student-level items and 13 group-level items, rated 1-4 by trained graduate observers (see the manuscript appendix).
* **Analytic sample:** 383 student ratings (36 students, 105 sessions, 9 groups). 79 student ratings in 16 sessions were rated by a second observer.

## Pipeline

Each script is numbered and sectioned (for example, 2.1, 2.2, ...). Each step
saves an `.rds` file that the next step reads, so steps can be run and
checked one at a time.

|Step|Script|What it does|Saves|
|-|-|-|-|
|1|`step01\_import.R`|Imports the Qualtrics export and maps its column blocks|n/a|
|2|`step02\_reshape.R`|Reshapes sessions (wide) to one row per student rating (long)|`step02\_long.rds`|
|3|`step03\_clean.R`|Cleans metadata, assigns team codes, codes observers, builds student IDs, removes absent students|`step03\_clean.rds`|
|4|`step04\_missing.R`|Missing-data analysis (Little's MCAR) and multiple imputation (mice, PMM, m = 20)|`step04\_imputed.rds`|
|5|`step05\_factorability.R`|Item distributions, Pearson vs. polychoric correlations, KMO and Bartlett|`step05\_matrices.rds`|
|6|`step06\_nfactors.R`|Number of factors: parallel analysis (95th percentile) and Velicer's MAP|`step06\_nfactors.rds`|
|7|`step07\_efa.R`|Student-level EFA (PAF, promax), item retention, robustness (Tucker's congruence)|`step07\_efa.rds`|
|8|`step08\_reliability.R`|Reliability (alpha, omega) and inter-rater reliability (ICC\[2,1], % within 0.5)|`step08\_reliability.rds`|
|9|`step09\_multilevel.R`|Multilevel variance decomposition and within-student EFA|`step09\_multilevel.rds`|
|10|`step10\_session.R`|Group-level (session) EFA and multilevel models linking group climate to student behavior (RQ5)|`step10\_session.rds`, `step10\_rq5.rds`|
|11|`step11\_tables.R`|Manuscript tables and session information|`output/paper1\_tables.xlsx`|

## Key decisions (documented in the scripts)

* **Correlations:** Pearson was used for the main analysis. Polychoric correlations were near-singular because of sparse response categories (KMO = .31) and served as a robustness check.
* **Missing data:** 0.9% of item cells were missing (MCAR not rejected). Imputed with predictive mean matching (m = 20); correlation matrices were pooled with Fisher's z.
* **Factor retention:** loading >= .40, cross-loading gap >= .15, MSA >= .50; items removed one at a time.
* **Primary observer:** where sessions were rated twice, one rating was designated primary for analysis and the other was used for inter-rater reliability.

## Main results

|Level|Factor|Items|alpha / omega|
|-|-|-|-|
|Student|Proactive engagement|5|.82 / .84|
|Student|Anti-social behavior|3|.86 / .86|
|Student|Response to not knowing|3|.70 / .73|
|Group|Inclusive collaboration|6|.78 / .80|
|Group|Social discord|3|.68 / .70|

## How to reproduce

1. Clone the repository and open the folder in RStudio as a project.
2. Put the data files in `data/raw/` and the lookup files in `data/private/` (see [`data/README.md`](data/README.md)). The data are not public.
3. Run `source("run\_all.R")`, or run `R/step01\_import.R` through `R/step11\_tables.R` in order.
4. Each script lists its expected results at the top and beside the lines that print them. Matching values confirm the run.

Software: R \[FILL: version] with readxl, dplyr, tidyr, psych,
naniar, mice, lme4, irr and writexl. The full environment is written to
`output/session\_info.txt`. Seed: 2026.

## Data availability

The observation data contain identifying information and are not shared.
See [`data/README.md`](data/README.md).

## License

Code: MIT License (see `LICENSE`).

