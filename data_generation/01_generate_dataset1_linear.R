# Part A: generate Dataset 1 (linear regression)
#
# Group members:
#   Abdul Baith bin Shaidan (24203201)
#   Nurul Shifa binti Ramli (24305054)
#   Syazwan Hazim bin Abd Ghani (24203218)
#   Muhammad Shazwan bin Mohd Shukri (24203263)
#
# Output: datasets/dataset1_linear.csv (400 rows, 4 variables)
# The reasons for each parameter are in data_generation/dataset1_linear.md

library(tidyverse)
library(here)

set.seed(2026)

n <- 400

# True values used to build the outcome ---------------------------------------
b0       <- 55    # mean QOL at 0 years, 0 activity, not obese
b_years  <- -0.20 # per year of working
b_pa     <- 2.50  # per activity point, not obese
b_obese  <- -3.00 # obese vs not obese when activity is 0
b_int    <- -1.40 # change in the activity slope if obese (slope = 1.10)
sigma    <- 8     # SD of the random error

# Normal draws limited to a range. Sampling inside the range avoids the pile-up
# of values at the limits that clipping would create.
rtnorm <- function(n, mean, sd, lower, upper) {
  p <- runif(n, pnorm(lower, mean, sd), pnorm(upper, mean, sd))
  qnorm(p, mean, sd)
}

# Generate --------------------------------------------------------------------
# Covariates are rounded first, so the outcome is built from the saved values.
dataset1 <- tibble(
  years_working = round(rtnorm(n, mean = 15, sd = 9, lower = 0, upper = 40), 1),
  phys_activity = round(rtnorm(n, mean = 5, sd = 2, lower = 0, upper = 10), 1),
  obesity = if_else(rbinom(n, 1, 0.35) == 1, "obese", "not obese")
) |>
  mutate(
    obese = as.integer(obesity == "obese"),
    qol = b0 + b_years * years_working + b_pa * phys_activity +
      b_obese * obese + b_int * phys_activity * obese +
      rnorm(n, 0, sigma),
    qol = round(qol, 1)
  ) |>
  select(qol, years_working, phys_activity, obesity)

# Check against the assignment brief before saving ----------------------------
stopifnot(
  nrow(dataset1) == 400,
  !anyNA(dataset1),
  between(dataset1$qol, 0, 100),
  between(dataset1$years_working, 0, 40),
  between(dataset1$phys_activity, 0, 10),
  setequal(dataset1$obesity, c("obese", "not obese"))
)

dir.create(here("datasets"), showWarnings = FALSE)
write_csv(dataset1, here("datasets", "dataset1_linear.csv"))
