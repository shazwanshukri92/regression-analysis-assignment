# Regression analysis assignment

## Purpose
Does obesity modify the association between physical activity and (1) quality of life and (2) depression, after adjusting for years worked? We answer the first question with multiple linear regression and the second with binary logistic regression, following the RREAAAPP workflow: Reason, Read, Explore, Assume, Apply, Assess, Present, Publish.

## Group members
- Abdul Baith bin Shaidan (24203201)
- Nurul Shifa binti Ramli (24305054)
- Syazwan Hazim bin Abd Ghani (24203218)
- Muhammad Shazwan bin Mohd Shukri (24203263)

## Data sources
Both datasets have 400 rows and were simulated in R. They do not describe real people. The reasons for each value are in the two documentation files in `data_generation/`.

| Dataset | File | Script | Seed |
|---|---|---|---|
| 1 | `datasets/dataset1_linear.csv` | `data_generation/01_generate_dataset1_linear.R` | 2026 |
| 2 | `datasets/dataset2_logistic.csv` | `data_generation/01_generate_dataset2_logistic.R` | 2027 |

### Data dictionary
| Variable | Dataset | Meaning | Type | Range or codes |
|---|---|---|---|---|
| `qol` | 1 | Quality of life score, in points (outcome) | Continuous | 0 to 100 |
| `depression` | 2 | Depression status (outcome) | Categorical | `not depressed` (reference), `depressed` (event) |
| `years_working` | 1 and 2 | Years worked | Continuous | 0 to 40 |
| `phys_activity` | 1 and 2 | Physical activity score, in points | Continuous | 0 to 10 |
| `obesity` | 1 and 2 | Obesity group | Categorical | `not obese` (reference), `obese` |

## Files
| Path | Content |
|---|---|
| `combined_report.qmd` | Report source |
| `linear.R` | Complete analysis of Dataset 1 |
| `logistic.R` | Complete analysis of Dataset 2 |
| `data_generation/` | Scripts that simulate the data, power checks (`00_...`) and documentation (`dataset1_linear.md`, `dataset2_logistic.md`) |
| `datasets/` | Data as CSV |

## Setup
1. Install R, Positron and Quarto.
2. In Positron, choose File > Open Folder and open this folder.
3. In the Console, install the packages once:

```r
install.packages(c("tidyverse", "dplyr", "here", "gtsummary", "broom",
                   "broom.helpers", "car", "performance", "lmtest", "pscl", "pROC"))
```

The report needs dplyr 1.2.0 or later, so dplyr is listed by name.

## Run order
1. In the Console, check the project folder with `here::here()`.
2. In the Terminal, run the analyses: `Rscript linear.R`, then `Rscript logistic.R`
3. In the Terminal, render the report: `quarto render combined_report.qmd`

The report runs both scripts itself, so step 3 alone also rebuilds every output. It takes about 1 to 5 minutes, depending on the computer.

The data files are already included. To simulate them again, run the two `01_...` scripts in `data_generation/` before step 2. The fixed seeds give identical files.

## Links
- GitHub repository: <https://github.com/shazwanshukri92/regression-analysis-assignment>
- Online report: <https://01a2caa9-32a9-efcc-1371-477ff82ba6d4.share.connect.posit.cloud/>
