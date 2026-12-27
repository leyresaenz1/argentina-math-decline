# Verification

## Checks
- **Official figures.** The pipeline reproduces all 40 published performance-level shares for primary 2016 to 2023 and all 10 for secondary 2024. The largest gap is 0.12 percentage points. See `results/QA_validation_table.csv`. Rows marked "superseded" compare against June 2025 figures that the Ministry later revised.
- **PISA.** Argentina's math means match the OECD's published values in the five cycles used, after rounding.
- **Internal consistency.** Composition plus returns equals the total change in every decomposition row.
- **Claim-by-claim audit.** Each number in the draft was traced to a script, an external source, or flagged as untraceable.

## What the audit caught
- **A silent coding error.** `haven::read_sav()` drops SPSS user-missing codes unless `user_na = TRUE`. In the PISA 2022 item file, skipped questions became missing instead of incorrect, which inflated the percentage correct. Affected results are not posted here.
- **An interval that was not one.** The upper bound of a bootstrap confidence interval in the school-closure DiD sat at the edge of the search grid. That block is under revision and has no results here.
- **Text that went beyond the tables.** Several draft sentences did not match the output they cited and were marked for correction.
