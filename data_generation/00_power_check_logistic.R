# Part A: power check for the Dataset 2 parameters
#
# Group members:
#   Abdul Baith bin Shaidan (24203201)
#   Nurul Shifa binti Ramli (24305054)
#   Syazwan Hazim bin Abd Ghani (24203218)
#   Muhammad Shazwan bin Mohd Shukri (24203263)
#
# Simulates 1000 datasets of n = 400 with the same true values as
# 01_generate_dataset2_logistic.R, and counts how often each effect has p < 0.05.
# It also reports the average percentage with depression.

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
  log_odds <- 0.30 + 0.05 * years - 0.55 * pa + 0.20 * obese +
    0.40 * pa * obese
  depressed <- rbinom(n, 1, plogis(log_odds))

  fit <- glm(depressed ~ years + pa * obese, family = binomial)
  p <- coef(summary(fit))[, "Pr(>|z|)"]

  c(
    power_years            = p[["years"]] < 0.05,
    power_interaction      = p[["pa:obese"]] < 0.05,
    depressed_all          = mean(depressed),
    depressed_not_obese    = mean(depressed[obese == 0]),
    depressed_obese        = mean(depressed[obese == 1])
  )
}

results <- replicate(n_sim, simulate_once())
print(round(rowMeans(results), 3))
