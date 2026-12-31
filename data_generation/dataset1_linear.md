# Data generation

**Group members:** Abdul Baith bin Shaidan (24203201), Nurul Shifa binti Ramli (24305054), Syazwan Hazim bin Abd Ghani (24203218), Muhammad Shazwan bin Mohd Shukri (24203263)

The data are simulated. No real person is described. The scripts were written with the help of Claude (Anthropic), as the brief allows generative AI for this part.

## Dataset 1: linear regression

- Script: `data_generation/01_generate_dataset1_linear.R` (seed 2026)
- Output: `datasets/dataset1_linear.csv` (400 rows, 4 variables, no missing values)

### Variables
| Variable | Meaning | How it was generated | Range in the data |
|---|---|---|---|
| `qol` | Quality of Life score, 0 to 100 | From the model below | 31.8 to 89.8 |
| `years_working` | Years of working, 0 to 40 | Normal, mean 15, SD 9, limited to 0 to 40 | 0.1 to 37.3 |
| `phys_activity` | Physical Activity score, 0 to 10 | Normal, mean 5, SD 2, limited to 0 to 10 | 0.5 to 9.6 |
| `obesity` | obese / not obese | 35% chance of obese | 153 obese (38%), 247 not obese |

The three covariates were generated independently of each other.

### Model
```
qol = 55 - 0.20 * years_working + 2.50 * phys_activity
      - 3.00 * obese - 1.40 * (phys_activity * obese) + error
error ~ Normal(0, 8)
```
`obese` is 1 for obese and 0 for not obese.

### Why these values
| Parameter | Value | Reason |
|---|---|---|
| Intercept | 55 | Places most scores near the middle of the 0 to 100 scale |
| `years_working` | -0.20 | A small decline: 2 points lower per 10 years |
| `phys_activity` | 2.50 | More activity goes with better quality of life in people who are not obese |
| `obesity` | -3.00 | A small gap when activity is 0 |
| Interaction | -1.40 | The activity slope is weaker in people with obesity: 2.50 - 1.40 = 1.10 |
| Error SD | 8 | Gives an R-squared of about 0.40, so the fit is realistic and not perfect |

These values are our own choices. They were not taken from published estimates.

### Checks
- **Power:** `data_generation/00_power_check_linear.R` simulated 1000 datasets with these values. The interaction had p < 0.05 in 90% of them, and `years_working` in 97%.
- **Range:** the script stops if any value is outside the range in the brief. No value was clipped or removed.
- **Repeatability:** running the script twice gave an identical file.
- **Recovery:** the interaction model fitted to the saved data gives estimates close to the true values, and every 95% CI contains the true value.

| Term | True | Estimate | 95% CI |
|---|---|---|---|
| Intercept | 55.00 | 56.00 | 53.04 to 58.95 |
| `years_working` | -0.20 | -0.22 | -0.32 to -0.12 |
| `phys_activity` | 2.50 | 2.30 | 1.78 to 2.82 |
| `obesity` (obese) | -3.00 | -2.61 | -7.28 to 2.05 |
| Interaction | -1.40 | -1.52 | -2.40 to -0.64 |

The `obesity` term alone is not statistically significant. In a model with an interaction it is the gap when activity is 0, which is the edge of the data, so it is estimated with little precision.

