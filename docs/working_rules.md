# Working rules for Claude Code

A shortened version of the instructions file read at the start of every session.

## Analysis
- Define the problem (level and gaps) before assuming any mechanism.
- Work is descriptive unless a design identifies an effect. Never write "X causes Y" for a descriptive result.
- Lead with the mean and the distribution, not "% below minimum".

## Fixed decisions, not reopened by the model
- Everything is weighted, always with the weight of the subject being analyzed.
- The socioeconomic index is re-standardized every wave, so cross-year plots use the within-year percentile, never the raw index.
- Schools with fewer than 5 tested students in the subject are left out of school-level plots.
- Panels meant to be compared share the same axis range.

## Mechanical rules
- Never modify or overwrite source data. Derived files get a new name.
- Every graph ships with its data and the script that reproduces it.
- Every graph is logged: what it shows, which waves it uses, which decisions were taken.

## When to stop
- If a variable, file or step does not exist, say so and stop. Do not create a proxy.
- If a choice affects weights, comparability or definitions, ask first.
- If the data contradict these rules, report the contradiction.
- Prefer "I can't verify this" to a plausible guess.
