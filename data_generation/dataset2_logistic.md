# Data generation: Dataset 2 (logistic regression)

**Group members:** Abdul Baith bin Shaidan (24203201), Nurul Shifa binti Ramli (24305054), Syazwan Hazim bin Abd Ghani (24203218), Muhammad Shazwan bin Mohd Shukri (24203263)

The data are simulated. No real person is described. The scripts were written with the help of Claude (Anthropic), as the brief allows generative AI for this part.

- Script: `data_generation/01_generate_dataset2_logistic.R` (seed 2027)
- Output: `datasets/dataset2_logistic.csv` (400 rows, 4 variables, no missing values)

## Variables
| Variable | Meaning | How it was generated | In the data |
|---|---|---|---|
| `depression` | depressed / not depressed | Random, using each person's probability from the model below | 142 depressed (35.5%), 258 not depressed |
| `years_working` | Years of working, 0 to 40 | Normal, mean 15, SD 9, limited to 0 to 40 | 0.0 to 38.5 |
| `phys_activity` | Physical Activity score, 0 to 10 | Normal, mean 5, SD 2, limited to 0 to 10 | 0.1 to 9.9 |
| `obesity` | obese / not obese | 35% chance of obese | 142 obese (35.5%), 258 not obese |

The three covariates were generated independently of each other, in the same way as Dataset 1 but with a different seed, so the people are different.

The totals for `depression` and `obesity` are the same (142 and 258) by chance. They are not the same people:

| | Depressed | Not depressed | Total |
|---|---|---|---|
| Not obese | 59 | 199 | 258 |
| Obese | 83 | 59 | 142 |
| Total | 142 | 258 | 400 |

## Model
```
log-odds of depression = 0.30 + 0.05 * years_working - 0.55 * phys_activity
                         + 0.20 * obese + 0.40 * (phys_activity * obese)
```
`obese` is 1 for obese and 0 for not obese. The log-odds are changed to a probability, and each person's outcome is drawn at random with that probability.

## Why these values
| Parameter | Log-odds | Odds ratio | Reason |
|---|---|---|---|
| Intercept | 0.30 | – | Gives depression in about 35% of people, so both outcomes are common enough to analyse |
| `years_working` | 0.05 | 1.05 | Slightly higher odds for each year of work |
| `phys_activity` | -0.55 | 0.58 | Lower odds with more activity in people who are not obese |
| `obesity` | 0.20 | 1.22 | A small difference when activity is 0 |
| Interaction | 0.40 | 1.49 | The activity effect is weaker in people with obesity: -0.55 + 0.40 = -0.15, an odds ratio of 0.86 |

These values are our own choices. They were not taken from published estimates. The proportion with depression is higher than in most real populations. We chose it to give the analysis enough cases.

## Checks
- **Choice of values:** six sets of values were compared by simulation before the data were generated. The first set detected the interaction in only 75% of datasets and `years_working` in 50%, so stronger effects were chosen.
- **Power:** `data_generation/00_power_check_logistic.R` simulated 1000 datasets with the final values. The interaction had p < 0.05 in 83% of them, and `years_working` in 90%.
- **Range:** the script stops if any value or code does not match the brief. No value was clipped or removed.
- **Repeatability:** running the script twice gave an identical file.
- **Recovery:** the interaction model fitted to the saved data gives 95% CIs that all contain the true value.

| Term (log-odds) | True | Estimate | 95% CI |
|---|---|---|---|
| Intercept | 0.30 | 0.64 | -0.31 to 1.61 |
| `years_working` | 0.05 | 0.04 | 0.01 to 0.07 |
| `phys_activity` | -0.55 | -0.54 | -0.74 to -0.36 |
| `obesity` (obese) | 0.20 | -0.14 | -1.41 to 1.15 |
| Interaction | 0.40 | 0.40 | 0.15 to 0.66 |
