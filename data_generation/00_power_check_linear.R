# Part A: power check for the Dataset 1 parameters
#
# Group members:
#   Abdul Baith bin Shaidan (24203201)
#   Nurul Shifa binti Ramli (24305054)
#   Syazwan Hazim bin Abd Ghani (24203218)
#   Muhammad Shazwan bin Mohd Shukri (24203263)
#
# Simulates 1000 datasets of n = 400 with the same true values as
# 01_generate_dataset1_linear.R, and counts how often each effect has p < 0.05.
# It also counts QOL values outside 0 to 100.

set.seed(1)

n <- 400
n_sim <- 1000

rtnorm <- function(n, mean, sd, lower, upper) {
  p <- runif(n, pnorm(lower, mean, sd), pnorm(upper, mean, sd))
  qnorm(p, mean, sd)
}

simulate_once <- function() {
  years <- round(rtnorm(n, 15, 9, 0, 40), 1)
  pa    <- round(rtnorm(n, 5, 2, 0, 10), 1)
  obese <- rbinom(n, 1, 0.35)
  qol   <- round(55 - 0.20 * years + 2.50 * pa - 3.00 * obese -
                   1.40 * pa * obese + rnorm(n, 0, 8), 1)

  fit <- summary(lm(qol ~ years + pa * obese))
  p <- coef(fit)[, "Pr(>|t|)"]

  c(
    power_years       = p[["years"]] < 0.05,
    power_interaction = p[["pa:obese"]] < 0.05,
    r_squared         = fit$r.squared,
    n_out_of_range    = sum(qol < 0 | qol > 100)
  )
}

results <- replicate(n_sim, simulate_once())
print(round(rowMeans(results), 3))
