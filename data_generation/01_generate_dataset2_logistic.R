# Part A: generate Dataset 2 (logistic regression)
#
# Group members:
#   Abdul Baith bin Shaidan (24203201)
#   Nurul Shifa binti Ramli (24305054)
#   Syazwan Hazim bin Abd Ghani (24203218)
#   Muhammad Shazwan bin Mohd Shukri (24203263)
#
# Output: datasets/dataset2_logistic.csv (400 rows, 4 variables)
# The reasons for each parameter are in data_generation/dataset2_logistic.md

library(tidyverse)
library(here)

# Different from Dataset 1 (seed 2026), so the two datasets hold different people
set.seed(2027)

n <- 400

# True values on the log-odds scale -------------------------------------------
b0      <- 0.30  # log-odds of depression at 0 years, 0 activity, not obese
b_years <- 0.05  # per year of working           (odds ratio 1.05)
b_pa    <- -0.55 # per activity point, not obese (odds ratio 0.58)
b_obese <- 0.20  # obese vs not obese when activity is 0 (odds ratio 1.22)
b_int   <- 0.40  # change in the activity slope if obese
                 # (slope = -0.15, odds ratio 0.86)

# Normal draws limited to a range. Sampling inside the range avoids the pile-up
# of values at the limits that clipping would create.
rtnorm <- function(n, mean, sd, lower, upper) {
  p <- runif(n, pnorm(lower, mean, sd), pnorm(upper, mean, sd))
  qnorm(p, mean, sd)
}

# Generate --------------------------------------------------------------------
# Covariates are rounded first, so the outcome is built from the saved values.
dataset2 <- tibble(
  years_working = round(rtnorm(n, mean = 15, sd = 9, lower = 0, upper = 40), 1),
  phys_activity = round(rtnorm(n, mean = 5, sd = 2, lower = 0, upper = 10), 1),
  obesity = if_else(rbinom(n, 1, 0.35) == 1, "obese", "not obese")
) |>
  mutate(
    obese = as.integer(obesity == "obese"),
    log_odds = b0 + b_years * years_working + b_pa * phys_activity +
      b_obese * obese + b_int * phys_activity * obese,
    # Each person's outcome is random, with their own probability of depression
    depression = if_else(rbinom(n, 1, plogis(log_odds)) == 1,
                         "depressed", "not depressed")
  ) |>
  select(depression, years_working, phys_activity, obesity)

# Check against the assignment brief before saving ----------------------------
stopifnot(
  nrow(dataset2) == 400,
  !anyNA(dataset2),
  between(dataset2$years_working, 0, 40),
  between(dataset2$phys_activity, 0, 10),
  setequal(dataset2$depression, c("depressed", "not depressed")),
  setequal(dataset2$obesity, c("obese", "not obese"))
)

dir.create(here("datasets"), showWarnings = FALSE)
write_csv(dataset2, here("datasets", "dataset2_logistic.csv"))
