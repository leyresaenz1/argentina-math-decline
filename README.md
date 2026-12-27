# Argentina's mathematics decline: a diagnosis

Code and selected results from my Second-Year Policy Analysis (Harvard Kennedy School, MPA/ID).
**Work in progress.** Results are descriptive unless stated otherwise and may change before the final version.

**Question.** Math scores in Argentina fell between 2016 and 2024. Who fell, when, and which explanations fit the data?

## What the data show so far

![P90 and P10 of math scores by wave](Results/G81b_top_bottom_two_phases_math.png)

1. **In secondary school, the top fell first.** Between 2016 and 2022 the 90th percentile dropped from 1.37 to 0.68 (2016 SD units), while the 10th percentile barely moved. The bottom fell between 2022 and 2024.
2. **Changes in student background do not account for it.** Secondary math fell 0.28 SD from 2019 to 2024. Observed composition moved the other way (+0.06 SD).
3. **Most score variance is within classrooms.** In secondary math 2024 it is about 70%, against 3% between provinces. Part of the within-classroom share is measurement error from a single test.

**Main caveat.** The secondary test lost range at the top: the highest observed math score fell from 880 in 2016 to 691 in 2022, close to the Advanced cut-off of 687.6. Part of the drop at P90, and much of the fall in the Advanced share (5.2% to 0.1%), may therefore be mechanical.

## Data

Nothing here contains microdata. To reproduce, download the public files and place them in the folders the scripts expect.

| Source | Used for | Coverage |
|---|---|---|
| Aprender (Argentine Ministry of Education) | Student scores and background | Primary 2016, 2018, 2021, 2023; secondary 2016, 2017, 2019, 2022, 2024; primary 2025 kept separate (scale comparability unverified) |
| Relevamiento Anual (school census) | School sector and location | 2016 to 2024 |
| PISA (OECD) | External check on trends | 2006, 2009, 2012, 2018, 2022. Argentina 2015 is excluded because it covers only Buenos Aires City |

## Code

| Step | Script | Output |
|---|---|---|
| 1. Clean and merge (primary and secondary) | `Cleaning/SYPA.do` | `*_clean_ra.dta` |
| 2. Loaders | `Graphs/student_base.R`, `Graphs/char_harmonize.R`, `Graphs/vc_load.R`, `Graphs/vc_nested.R` | Harmonized characteristics |
| 3. Validation | `Analysis/validation/QA1_reproduce_official.R` | `Results/QA_validation_table.csv` |
| 4. Distribution by wave | `Analysis/top_trajectory/TT1_top_bottom_trajectory.R` | `Results/TT1_trajectory_by_wave.csv` |
| 5. Decomposition (OLS, RIF, Oaxaca) | `Analysis/change_regressions/change_regressions.R` | `Results/oaxaca_decomposition.csv` |
| 6. Variance components | `Graphs/G22_variance_decomposition_classroom.R` | `Results/G22_*.png` |
| 7. PISA trends | `Analysis/pisa/pisa_trajectory.R` | `Results/pisa_trajectory_clean.csv` |
| 8. School-closure DiD | `Analysis/did_closure/closure_did_estimate.R` | Under revision; no results posted |

Set the environment variable `SYPA_ROOT` to the folder holding the data and the code, then run in this order. Written for R 4.3.2 (`haven`, `data.table`, `ggplot2`, `patchwork`, `xtable`, `writexl`) and Stata for step 1.
The validation script also reads tables from parts of the project not posted here, so its last checks will not run from this repository alone.

## How I worked with Claude Code

I directed the analysis and ran it through Claude Code in VS Code:

1. I specify the question, the databases and waves to use, how to handle them, and the rules to follow, summarized in [`docs/working_rules.md`](docs/working_rules.md).
2. Claude Code writes and runs the analysis.
3. For each graph it hands back the figure, an Excel file with the plotted data, and the R script that reproduces both.
4. I re-run the scripts and check the results. The checks, and what they caught, are in [`docs/verification.md`](docs/verification.md).

## Author

Leyre Sáenz Guillén, MPA/ID candidate, Harvard Kennedy School. Errors are mine.
