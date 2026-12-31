# logistic.R
# Binary logistic regression of depression (Dataset 2), in RREAAAPP order
#
# Group members:
#   Abdul Baith bin Shaidan (24203201)
#   Nurul Shifa binti Ramli (24305054)
#   Syazwan Hazim bin Abd Ghani (24203218)
#   Muhammad Shazwan bin Mohd Shukri (24203263)
#
# Input : datasets/dataset2_logistic.csv (never changed by this script)
# Output: outputs/logistic/ (tables as CSV, figures as PNG, session-info.txt)
#
# Run the whole script from the project folder:
#   Terminal: Rscript logistic.R
#   Console : source("logistic.R")

# Setup ------------------------------------------------------------------------

# Install once, in the Console, not in this script:
# install.packages(c("tidyverse", "dplyr", "here", "gtsummary", "broom",
#                    "car", "performance", "pscl", "pROC"))
# The report needs dplyr 1.2.0 or later.

packages <- c("tidyverse", "here", "gtsummary", "broom",
              "car", "performance", "pscl", "pROC")
not_installed <- packages[!packages %in% rownames(installed.packages())]
if (length(not_installed) > 0) {
  stop("Install these packages first: ", paste(not_installed, collapse = ", "))
}

library(tidyverse)
library(here)
library(gtsummary)
library(broom)
library(car)
library(performance)
library(pscl)
library(pROC)

# Stop early if R was started in the wrong folder
if (!file.exists(here("datasets", "dataset2_logistic.csv"))) {
  stop("Wrong project root: ", here(), ". Open the project folder first.")
}

dir.create(here("outputs", "logistic", "tables"),
           recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "logistic", "figures"),
           recursive = TRUE, showWarnings = FALSE)

save_table <- function(x, name) {
  write_csv(x, here("outputs", "logistic", "tables", paste0(name, ".csv")))
}

save_figure <- function(plot, name, width = 7, height = 4.5) {
  ggsave(here("outputs", "logistic", "figures", paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = "white")
  if (interactive()) print(plot)
}

theme_set(
  theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(), legend.position = "top")
)

# Each obesity group keeps one colour and one line type in every figure.
# Depression status uses greys, so the two groupings are never confused.
group_colours  <- c("not obese" = "#257de0", "obese" = "#f47230")
group_lines    <- c("not obese" = "solid", "obese" = "longdash")
status_colours <- c("not depressed" = "grey75", "depressed" = "grey25")

axis_labels <- c(
  years_working = "Years worked (years)",
  phys_activity = "Physical activity score (0-10 points)"
)

# 1. Reason --------------------------------------------------------------------

# Question: does obesity modify the association between physical activity and
#   depression, after adjusting for years worked?
# Observation unit: one simulated person (one row).
# Null hypothesis: the coefficient of phys_activity:obesity is 0, so the
#   activity odds ratio is the same in both groups.
# Model: depression has two possible values, so binary logistic regression is
#   used. It keeps every predicted probability between 0 and 1.

# 2. Read ----------------------------------------------------------------------

data_path <- here("datasets", "dataset2_logistic.csv")
checksum_before <- unname(tools::md5sum(data_path))

raw <- read_csv(
  data_path,
  col_types = cols(
    depression = col_character(),
    years_working = col_double(),
    phys_activity = col_double(),
    obesity = col_character()
  )
)

glimpse(raw)

data_checks <- tibble(
  check = c(
    "Rows",
    "Columns",
    "Missing values",
    "Fully duplicated rows",
    "years_working outside 0-40",
    "phys_activity outside 0-10",
    "obesity codes other than 'obese' / 'not obese'",
    "depression codes other than 'depressed' / 'not depressed'"
  ),
  result = c(
    nrow(raw),
    ncol(raw),
    sum(is.na(raw)),
    sum(duplicated(raw)),
    sum(!between(raw$years_working, 0, 40)),
    sum(!between(raw$phys_activity, 0, 10)),
    sum(!raw$obesity %in% c("not obese", "obese")),
    sum(!raw$depression %in% c("not depressed", "depressed"))
  )
)
data_checks
save_table(data_checks, "01_data_checks")

# glm() models the probability of the second level, so "depressed" is the event.
# record = row number in the CSV, used to trace influential records.
dat <- raw |>
  mutate(
    record     = row_number(),
    depression = factor(depression, levels = c("not depressed", "depressed")),
    obesity    = factor(obesity, levels = c("not obese", "obese")),
    event      = as.integer(depression == "depressed")
  )
n_obs    <- nrow(dat)
n_events <- sum(dat$event)

# 3. Explore -------------------------------------------------------------------

summarise_continuous <- function(data) {
  data |>
    pivot_longer(c(years_working, phys_activity),
                 names_to = "variable", values_to = "value") |>
    summarise(
      n = n(), mean = mean(value), sd = sd(value), median = median(value),
      q1 = quantile(value, 0.25), q3 = quantile(value, 0.75), iqr = IQR(value),
      min = min(value), max = max(value),
      .by = c(group, variable)
    )
}

summary_continuous <- bind_rows(
  dat |> mutate(group = "all") |> summarise_continuous(),
  dat |> arrange(depression) |> mutate(group = as.character(depression)) |>
    summarise_continuous(),
  dat |> arrange(obesity) |> mutate(group = as.character(obesity)) |>
    summarise_continuous()
) |>
  mutate(across(mean:max, \(x) round(x, 2)))
summary_continuous
save_table(summary_continuous, "02_summary_continuous")

summary_categorical <- bind_rows(
  dat |> count(level = depression) |> mutate(variable = "depression"),
  dat |> count(level = obesity) |> mutate(variable = "obesity")
) |>
  mutate(percent = round(100 * n / sum(n), 1), .by = variable) |>
  select(variable, level, n, percent)
summary_categorical
save_table(summary_categorical, "03_summary_categorical")

depression_by_obesity <- dat |>
  count(obesity, depression) |>
  mutate(percent = round(100 * n / sum(n), 1), .by = obesity)
depression_by_obesity
save_table(depression_by_obesity, "04_depression_by_obesity")

correlation_matrix <- dat |>
  select(years_working, phys_activity) |>
  cor(method = "pearson")
correlation_table <- correlation_matrix |>
  round(3) |>
  as_tibble(rownames = "variable")
correlation_table
save_table(correlation_table, "05_correlation_matrix")

dat_long <- dat |>
  pivot_longer(c(years_working, phys_activity),
               names_to = "variable", values_to = "value") |>
  mutate(variable = factor(variable, levels = names(axis_labels),
                           labels = axis_labels))

fig_histograms <- ggplot(dat_long, aes(value)) +
  geom_histogram(bins = 25, fill = "grey55", colour = "white") +
  facet_wrap(~variable, scales = "free", strip.position = "bottom") +
  labs(x = NULL, y = "Number of people") +
  theme(strip.placement = "outside")
save_figure(fig_histograms, "01_histograms", width = 8, height = 3.8)

box_by <- function(group, colours, x_label) {
  ggplot(dat_long, aes(.data[[group]], value, fill = .data[[group]])) +
    geom_boxplot(width = 0.55, alpha = 0.75, show.legend = FALSE) +
    facet_wrap(~variable, scales = "free_y", strip.position = "left") +
    scale_fill_manual(values = colours) +
    labs(x = x_label, y = NULL) +
    theme(strip.placement = "outside")
}
fig_box_depression <- box_by("depression", status_colours, "Depression status")
fig_box_obesity    <- box_by("obesity", group_colours, "Obesity group")
save_figure(fig_box_depression, "02_boxplots_by_depression",
            width = 8, height = 4)
save_figure(fig_box_obesity, "03_boxplots_by_obesity", width = 8, height = 4)

fig_scatter <- ggplot(dat, aes(years_working, phys_activity)) +
  geom_point(aes(shape = depression, colour = depression), size = 2) +
  scale_colour_manual(values = c("not depressed" = "grey60",
                                 "depressed" = "black")) +
  scale_shape_manual(values = c("not depressed" = 1, "depressed" = 17)) +
  facet_wrap(~obesity) +
  labs(x = axis_labels[["years_working"]], y = axis_labels[["phys_activity"]],
       colour = "Depression status", shape = "Depression status")
save_figure(fig_scatter, "04_scatter_activity_years", width = 8, height = 4.4)

bar_counts <- function(which_variable, x_label) {
  summary_categorical |>
    filter(variable == which_variable) |>
    ggplot(aes(level, n)) +
    geom_col(width = 0.5, fill = "grey55") +
    geom_text(aes(label = paste0(n, " (", percent, "%)")), vjust = -0.5) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(x = x_label, y = "Number of people")
}
fig_bar_depression <- bar_counts("depression", "Depression status")
fig_bar_obesity    <- bar_counts("obesity", "Obesity group")
save_figure(fig_bar_depression, "05_bar_depression", width = 5, height = 4)
save_figure(fig_bar_obesity, "06_bar_obesity", width = 5, height = 4)

fig_bar_both <- ggplot(depression_by_obesity,
                       aes(obesity, percent, fill = depression)) +
  geom_col(width = 0.6, position = position_dodge(width = 0.65)) +
  geom_text(aes(label = paste0(percent, "%\n(n = ", n, ")")),
            position = position_dodge(width = 0.65), vjust = -0.2, size = 3.5,
            lineheight = 0.9) +
  scale_fill_manual(values = status_colours) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Obesity group", y = "Percentage of the obesity group (%)",
       fill = "Depression status")
save_figure(fig_bar_both, "07_bar_depression_by_obesity",
            width = 6, height = 4.4)

# 4. Assume --------------------------------------------------------------------

# Checked before fitting: completeness, coding, ranges, and empty cells in the
#   depression by obesity table (a sign of separation).
# Judged from the design: independence. Each row was generated separately, with
#   no clusters and no repeated measures.
# Checked before and after fitting: linearity in the logit.
# Needs a fitted model, so checked in Assess: residual patterns, VIF,
#   convergence, separation, influence and calibration.

# Observed log-odds of depression in groups of similar size. Adding 0.5 avoids
# taking the log of zero.
observed_logit <- function(data, x, groups) {
  data |>
    mutate(bin = ntile(.data[[x]], groups), .by = obesity) |>
    summarise(value = mean(.data[[x]]), events = sum(event), n = n(),
              .by = c(obesity, bin)) |>
    mutate(logit = log((events + 0.5) / (n - events + 0.5)),
           variable = axis_labels[[x]])
}
empirical_logits <- bind_rows(
  observed_logit(dat, "phys_activity", 8),
  observed_logit(dat, "years_working", 8)
)
save_table(empirical_logits, "06_empirical_logits")

fig_empirical_logit <- ggplot(
  empirical_logits, aes(value, logit, colour = obesity, linetype = obesity)
) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.8) +
  geom_point(size = 2) +
  facet_wrap(~variable, scales = "free_x", strip.position = "bottom") +
  scale_colour_manual(values = group_colours) +
  scale_linetype_manual(values = group_lines) +
  labs(x = NULL, y = "Observed log-odds of depression",
       colour = "Obesity group", linetype = "Obesity group") +
  theme(strip.placement = "outside")
save_figure(fig_empirical_logit, "08_empirical_logit", width = 8, height = 4.4)

# 5. Apply ---------------------------------------------------------------------

m1 <- glm(depression ~ years_working + phys_activity + obesity,
          family = binomial(link = "logit"), data = dat)
m2 <- glm(depression ~ years_working + phys_activity + obesity +
            phys_activity:obesity,
          family = binomial(link = "logit"), data = dat)
models <- list(M1 = m1, M2 = m2)

# The likelihood-ratio test is valid only if both models use the same rows
stopifnot(identical(rownames(model.frame(m1)), rownames(model.frame(m2))))

# Log-odds with profile-likelihood 95% CIs. Odds ratios are their exponentials.
tidy_logit <- function(m) {
  tidy(m, conf.int = TRUE) |>
    mutate(odds_ratio = exp(estimate),
           or_low = exp(conf.low), or_high = exp(conf.high))
}
coefficients_all <- models |>
  map(tidy_logit) |>
  list_rbind(names_to = "model")
coefficients_all
save_table(coefficients_all, "07_coefficients_m1_m2")

# H0: the phys_activity:obesity coefficient is 0
lr_test <- anova(m1, m2, test = "Chisq")
likelihood_ratio <- tibble(
  comparison = "M2 vs M1",
  df         = lr_test$Df[2],
  chi_square = lr_test$Deviance[2],
  p_value    = lr_test$`Pr(>Chi)`[2]
)
likelihood_ratio
save_table(likelihood_ratio, "08_likelihood_ratio_test")

mcfadden <- function(m) {
  # pR2() prints a message about the null model, which is not needed here
  invisible(capture.output(r2 <- pR2(m)))
  r2[["McFadden"]]
}
model_fit <- compare_performance(m1, m2, metrics = c("AIC", "BIC")) |>
  as_tibble() |>
  transmute(model = names(models), AIC, BIC,
            log_likelihood = map_dbl(models, \(m) as.numeric(logLik(m))),
            mcfadden_r2 = map_dbl(models, mcfadden))
model_fit
save_table(model_fit, "09_model_fit")

# 6. Assess --------------------------------------------------------------------

## Linearity in the logit ----

# Two standard checks for each continuous covariate: add a squared term, and add
# a Box-Tidwell term x*log(x). One is added to x first because log(0) is not
# defined and years_working includes 0.
logit_linearity <- function(m) {
  extra_terms <- tribble(
    ~covariate,      ~test,          ~term,
    "years_working", "Squared term", "I(years_working^2)",
    "phys_activity", "Squared term", "I(phys_activity^2)",
    "years_working", "Box-Tidwell",
      "I((years_working + 1) * log(years_working + 1))",
    "phys_activity", "Box-Tidwell",
      "I((phys_activity + 1) * log(phys_activity + 1))"
  )
  extra_terms |>
    mutate(result = map(term, \(t) {
      bigger <- update(m, as.formula(paste(". ~ . +", t)))
      a <- anova(m, bigger, test = "Chisq")
      tibble(chi_square = a$Deviance[2], p_value = a$`Pr(>Chi)`[2])
    })) |>
    unnest(result) |>
    select(-term)
}
linearity_tests <- models |>
  map(logit_linearity) |>
  list_rbind(names_to = "model")
linearity_tests
save_table(linearity_tests, "10_linearity_in_logit")

# Residuals, fitted values and influence measures for every record
diagnostics <- models |>
  map(\(m) {
    augment(m, data = dat, type.predict = "response") |>
      mutate(raw_resid = event - .fitted,
             pearson_resid = rstandard(m, type = "pearson"))
  }) |>
  list_rbind(names_to = "model")

# A single 0/1 residual shows little, so residuals are averaged in 20 bins.
# About 95% of the averages should lie within 2 standard errors of 0.
bin_residuals <- function(data, x) {
  data |>
    mutate(bin = ntile(.data[[x]], 20), .by = model) |>
    summarise(value = mean(.data[[x]]), mean_resid = mean(raw_resid),
              limit = 2 * sqrt(sum(.fitted * (1 - .fitted))) / n(),
              .by = c(model, bin))
}
binned <- bind_rows(
  bin_residuals(diagnostics, ".fitted") |>
    mutate(panel = "Predicted probability"),
  bin_residuals(diagnostics, "phys_activity") |>
    mutate(panel = axis_labels[["phys_activity"]]),
  bin_residuals(diagnostics, "years_working") |>
    mutate(panel = axis_labels[["years_working"]])
) |>
  mutate(panel = fct_inorder(panel))
binned_summary <- binned |>
  summarise(bins = n(), inside_limits = sum(abs(mean_resid) <= limit),
            .by = c(model, panel))
binned_summary
save_table(binned_summary, "11_binned_residual_summary")

fig_binned <- ggplot(binned, aes(value, mean_resid)) +
  geom_ribbon(aes(ymin = -limit, ymax = limit), fill = "grey88") +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_point(size = 1.8, colour = "grey20") +
  facet_grid(model ~ panel, scales = "free_x", switch = "x") +
  labs(x = NULL, y = "Average residual (observed - predicted)") +
  theme(strip.placement = "outside")
save_figure(fig_binned, "09_binned_residuals", width = 9, height = 5)

## Multicollinearity ----

# In M2 the ordinary VIF is high only because the interaction is built from its
# own main effects. The generalised VIF (Fox and Monette) treats activity,
# obesity and their interaction as one block. car::vif() offers this for linear
# models only, so it is calculated here from the coefficient correlations.
gvif_block <- function(m, block) {
  r <- cov2cor(vcov(m)[-1, -1])
  inside <- colnames(r) %in% block
  det(r[inside, inside, drop = FALSE]) *
    det(r[!inside, !inside, drop = FALSE]) / det(r)
}
activity_block <- c("phys_activity", "obesityobese",
                    "phys_activity:obesityobese")

collinearity <- bind_rows(
  enframe(vif(m1), name = "predictor", value = "vif") |>
    mutate(model = "M1", method = "VIF", df = 1),
  enframe(suppressMessages(vif(m2)), name = "predictor", value = "vif") |>
    mutate(model = "M2", method = "VIF", df = 1),
  tibble(
    predictor = c("years_working", "activity, obesity and interaction"),
    vif = c(gvif_block(m2, "years_working"), gvif_block(m2, activity_block)),
    model = "M2", method = "Generalised VIF", df = c(1, 3)
  )
) |>
  mutate(adjusted = vif^(1 / (2 * df))) |>
  select(model, method, predictor, vif, df, adjusted)
collinearity
save_table(collinearity, "12_collinearity")

## Convergence and separation ----

separation_checks <- models |>
  map(\(m) {
    tibble(
      converged = m$converged,
      iterations = m$iter,
      largest_abs_coefficient = max(abs(coef(m))),
      largest_se = max(sqrt(diag(vcov(m)))),
      lowest_probability = min(fitted(m)),
      highest_probability = max(fitted(m)),
      smallest_cell = min(table(dat$obesity, dat$depression))
    )
  }) |>
  list_rbind(names_to = "model")
separation_checks
save_table(separation_checks, "13_convergence_separation")

## Influential records ----

# Screening rules. A flag means "look at this record", not "delete it".
#   Cook's distance > 4/n, |DFBETAS| > 2/sqrt(n), leverage > 2p/n,
#   |standardised Pearson residual| > 2 (p = number of coefficients)
dfbetas_long <- models |>
  map(\(m) {
    dfbetas(m) |>
      as_tibble() |>
      mutate(record = dat$record) |>
      pivot_longer(-record, names_to = "term", values_to = "dfbetas")
  }) |>
  list_rbind(names_to = "model")

max_dfbetas <- dfbetas_long |>
  summarise(max_abs_dfbetas = max(abs(dfbetas)), .by = c(model, record))

influence_all <- diagnostics |>
  left_join(max_dfbetas, by = c("model", "record")) |>
  mutate(
    p = map_int(models, \(m) length(coef(m)))[model],
    flag_cook     = .cooksd > 4 / n_obs,
    flag_dfbetas  = max_abs_dfbetas > 2 / sqrt(n_obs),
    flag_leverage = .hat > 2 * p / n_obs,
    flag_residual = abs(pearson_resid) > 2
  ) |>
  select(model, record, depression, years_working, phys_activity, obesity,
         predicted = .fitted, pearson_resid, cooks_distance = .cooksd,
         max_abs_dfbetas, leverage = .hat, starts_with("flag_"))

influence_counts <- influence_all |>
  summarise(
    across(starts_with("flag_"), sum),
    max_cooks_distance = max(cooks_distance),
    max_abs_dfbetas = max(max_abs_dfbetas),
    max_leverage = max(leverage),
    .by = model
  )
influence_counts
save_table(influence_counts, "14_influence_counts")

influence_flagged <- influence_all |>
  filter(if_any(starts_with("flag_"))) |>
  arrange(model, desc(cooks_distance))
influence_flagged
save_table(influence_flagged, "15_influence_flagged_records")

fig_cook <- ggplot(influence_all, aes(record, cooks_distance)) +
  geom_segment(aes(xend = record, yend = 0), colour = "grey40") +
  geom_hline(yintercept = 4 / n_obs, linetype = "dashed") +
  geom_text(data = slice_max(influence_all, cooks_distance, n = 2, by = model),
            aes(label = record), vjust = -0.5, size = 3.3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  facet_wrap(~model) +
  labs(x = "Record (row number)", y = "Cook's distance")
save_figure(fig_cook, "10_cooks_distance", width = 8, height = 4)

leverage_cutoffs <- tibble(
  model  = names(models),
  cutoff = 2 * map_int(models, \(m) length(coef(m))) / n_obs
)
fig_leverage <- ggplot(influence_all, aes(leverage, pearson_resid)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_hline(yintercept = c(-2, 2), linetype = "dashed", colour = "grey50") +
  geom_vline(data = leverage_cutoffs, aes(xintercept = cutoff),
             linetype = "dashed", colour = "grey50") +
  geom_point(aes(colour = obesity), alpha = 0.6) +
  scale_colour_manual(values = group_colours) +
  facet_wrap(~model) +
  labs(x = "Leverage", y = "Standardised Pearson residual",
       colour = "Obesity group")
save_figure(fig_leverage, "11_leverage_residuals", width = 8, height = 4.4)

fig_dfbetas <- dfbetas_long |>
  filter(model == "M2", term != "(Intercept)") |>
  ggplot(aes(record, dfbetas)) +
  geom_segment(aes(xend = record, yend = 0), colour = "grey40") +
  geom_hline(yintercept = c(-1, 1) * 2 / sqrt(n_obs), linetype = "dashed") +
  facet_wrap(~term) +
  labs(x = "Record (row number)", y = "DFBETAS (M2)")
save_figure(fig_dfbetas, "12_dfbetas_m2", width = 8, height = 5)

## Bootstrap ----

# Resampling people with replacement gives (1) a check on the uncertainty of the
# interaction that does not rely on large-sample theory, and (2) a fairer AUC.
# An AUC from the same data used to fit the model is slightly too high
# ("optimism"), and the bootstrap estimates by how much.
auc_rank <- function(probability, event) {
  n1 <- sum(event)
  n0 <- length(event) - n1
  (sum(rank(probability)[event == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

interaction_term <- "phys_activity:obesityobese"
set.seed(2027)
bootstrap <- map(1:1000, \(i) {
  resample <- slice_sample(dat, n = n_obs, replace = TRUE)
  imap(models, \(m, name) {
    refit <- update(m, data = resample)
    tibble(
      model = name,
      interaction = coef(refit)[interaction_term],
      optimism = auc_rank(fitted(refit), resample$event) -
        auc_rank(predict(refit, dat, type = "response"), dat$event)
    )
  }) |> list_rbind()
}) |>
  list_rbind()

boot_interaction <- bootstrap |> filter(model == "M2") |> pull(interaction)

## Sensitivity of the estimates ----

# The main results always keep all records
refit_without <- function(m, name, rule) {
  drop <- influence_all |>
    filter(model == name) |>
    filter({{ rule }}) |>
    pull(record)
  update(m, data = filter(dat, !record %in% drop))
}

sensitivity <- imap(models, \(m, name) {
  fits <- list(
    "All records (main result)" = m,
    "Without Cook's distance > 4/n" = refit_without(m, name, flag_cook),
    "Without records flagged by Cook, DFBETAS and leverage" =
      refit_without(m, name, flag_cook & flag_dfbetas & flag_leverage)
  )
  imap(fits, \(fit, label) {
    tidy_logit(fit) |> mutate(analysis = label, n = nobs(fit))
  }) |> list_rbind()
}) |>
  list_rbind(names_to = "model") |>
  select(model, analysis, n, term, estimate, std.error, conf.low, conf.high,
         odds_ratio, or_low, or_high, p.value)
save_table(sensitivity, "16_sensitivity_all_terms")

boot_ci <- unname(quantile(boot_interaction, c(0.025, 0.975)))
sensitivity_interaction <- sensitivity |>
  filter(term == interaction_term) |>
  select(-model, -term) |>
  add_row(
    analysis = "All records, bootstrap SE and CI", n = n_obs,
    estimate = coef(m2)[[interaction_term]], std.error = sd(boot_interaction),
    conf.low = boot_ci[1], conf.high = boot_ci[2],
    odds_ratio = exp(coef(m2)[[interaction_term]]),
    or_low = exp(boot_ci[1]), or_high = exp(boot_ci[2]),
    .after = 1
  ) |>
  mutate(change_percent =
           100 * (estimate - estimate[1]) / abs(estimate[1]))
sensitivity_interaction
save_table(sensitivity_interaction, "17_sensitivity_interaction")

## Discrimination and calibration (extra checks) ----

roc_curves <- map(models, \(m) {
  roc(dat$event, fitted(m), levels = c(0, 1), direction = "<", quiet = TRUE)
})
discrimination <- imap(roc_curves, \(r, name) {
  ci <- as.numeric(ci.auc(r))
  hosmer <- performance_hosmer(models[[name]], n_bins = 10)
  tibble(
    model = name, auc = ci[2], auc_low = ci[1], auc_high = ci[3],
    auc_corrected = ci[2] - mean(bootstrap$optimism[bootstrap$model == name]),
    brier_score = mean((dat$event - fitted(models[[name]]))^2),
    hosmer_chi_square = hosmer$chisq, hosmer_df = hosmer$df,
    hosmer_p_value = hosmer$p.value
  )
}) |>
  list_rbind()
discrimination
save_table(discrimination, "18_discrimination_calibration")

fig_roc <- imap(roc_curves, \(r, name) {
  tibble(model = name, sensitivity = r$sensitivities,
         false_positive = 1 - r$specificities)
}) |>
  list_rbind() |>
  arrange(model, false_positive, sensitivity) |>
  ggplot(aes(false_positive, sensitivity, linetype = model, colour = model)) +
  geom_abline(colour = "grey80") +
  geom_step(linewidth = 0.8) +
  scale_colour_manual(values = c(M1 = "grey55", M2 = "black")) +
  scale_linetype_manual(values = c(M1 = "22", M2 = "solid")) +
  coord_equal() +
  labs(x = "1 - specificity", y = "Sensitivity",
       colour = "Model", linetype = "Model")
save_figure(fig_roc, "13_roc_curves", width = 5, height = 5)

calibration <- diagnostics |>
  mutate(bin = ntile(.fitted, 10), .by = model) |>
  summarise(predicted = mean(.fitted), observed = mean(event), n = n(),
            .by = c(model, bin))
save_table(calibration, "19_calibration_groups")

fig_calibration <- ggplot(calibration, aes(predicted, observed)) +
  geom_abline(colour = "grey60") +
  geom_point(size = 2.2, colour = "grey20") +
  facet_wrap(~model) +
  coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(x = "Mean predicted probability", y = "Observed proportion depressed")
save_figure(fig_calibration, "14_calibration", width = 8, height = 4.4)

# 7. Present -------------------------------------------------------------------

table_characteristics <- dat |>
  select(depression, years_working, phys_activity, obesity) |>
  tbl_summary(
    by = depression,
    statistic = all_continuous() ~ "{mean} ({sd})",
    digits = list(all_continuous() ~ 1, all_categorical() ~ c(0, 1)),
    label = list(years_working ~ "Years worked (years)",
                 phys_activity ~ "Physical activity (points)",
                 obesity ~ "Obesity group")
  ) |>
  add_overall()

# One table with both models side by side
fmt <- function(x, digits = 2) formatC(x, format = "f", digits = digits)
fmt_ci <- function(x, low, high, digits = 2) {
  paste0(fmt(x, digits), " (", fmt(low, digits), ", ", fmt(high, digits), ")")
}
fmt_p <- function(p) if_else(p < 0.001, "<0.001", fmt(p, 3))

term_labels <- c(
  "(Intercept)"                = "Intercept",
  "years_working"              = "Years worked (per year)",
  "phys_activity"              = "Physical activity (per point)",
  "obesityobese"               = "Obese vs not obese",
  "phys_activity:obesityobese" = "Physical activity x obese"
)

coefficient_rows <- coefficients_all |>
  transmute(
    model,
    characteristic = factor(term_labels[term], levels = term_labels),
    log_odds   = fmt_ci(estimate, conf.low, conf.high, 3),
    se         = fmt(std.error, 3),
    odds_ratio = fmt_ci(odds_ratio, or_low, or_high),
    p_value    = fmt_p(p.value)
  ) |>
  pivot_wider(names_from = model, values_from = log_odds:p_value,
              names_glue = "{model}_{.value}", names_vary = "slowest") |>
  mutate(characteristic = as.character(characteristic))

fit_rows <- tibble(
  characteristic = c("Sample size", "People with depression", "AIC",
                     "McFadden's pseudo-R²"),
  M1_log_odds = c(n_obs, n_events, fmt(model_fit$AIC[1], 1),
                  fmt(model_fit$mcfadden_r2[1], 3)),
  M2_log_odds = c(n_obs, n_events, fmt(model_fit$AIC[2], 1),
                  fmt(model_fit$mcfadden_r2[2], 3))
)
table_models <- bind_rows(coefficient_rows, fit_rows)
table_models
save_table(table_models, "20_model_comparison")

# Group-specific odds ratios. Refitting M2 with another reference group, or with
# activity measured from another score, gives the same model. It only changes
# which contrast is printed, so each one gets its own profile-likelihood CI.
pick_term <- function(m, which_term) {
  tidy_logit(m) |> filter(term == which_term) |> select(-term, -statistic)
}
m2_obese_reference <- update(
  m2, data = mutate(dat, obesity = fct_relevel(obesity, "obese"))
)
activity_effects <- bind_rows(
  "Not obese: per activity point" = pick_term(m2, "phys_activity"),
  "Obese: per activity point" = pick_term(m2_obese_reference, "phys_activity"),
  "Ratio of the two odds ratios (interaction)" =
    pick_term(m2, interaction_term),
  .id = "quantity"
)
activity_effects
save_table(activity_effects, "21_activity_odds_ratios")

obesity_contrasts <- c(0, 2.5, 5, 7.5) |>
  map(\(a) {
    m2 |>
      update(data = mutate(dat, phys_activity = phys_activity - a)) |>
      pick_term("obesityobese") |>
      mutate(phys_activity = a, .before = 1)
  }) |>
  list_rbind()
obesity_contrasts
save_table(obesity_contrasts, "22_obesity_odds_ratios")

# Predicted probabilities, with years worked held at the sample mean in both
# groups. CIs are built on the log-odds scale, so they stay between 0 and 1.
years_reference <- round(mean(dat$years_working), 1)

predict_probability <- function(grid) {
  p <- predict(m2, newdata = grid, type = "link", se.fit = TRUE)
  grid |>
    mutate(probability = plogis(p$fit),
           conf.low  = plogis(p$fit - qnorm(0.975) * p$se.fit),
           conf.high = plogis(p$fit + qnorm(0.975) * p$se.fit))
}

predictions <- dat |>
  reframe(
    phys_activity = seq(min(phys_activity), max(phys_activity),
                        length.out = 100),
    .by = obesity
  ) |>
  mutate(years_working = years_reference) |>
  predict_probability()
save_table(predictions, "23_predicted_probabilities")

fig_interaction <- ggplot(
  predictions,
  aes(phys_activity, probability, colour = obesity, fill = obesity,
      linetype = obesity)
) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha = 0.18, colour = NA) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = group_colours) +
  scale_fill_manual(values = group_colours) +
  scale_linetype_manual(values = group_lines) +
  scale_x_continuous(breaks = seq(0, 10, 2), limits = c(0, 10)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  labs(x = axis_labels[["phys_activity"]],
       y = "Predicted probability of depression",
       colour = "Obesity group", fill = "Obesity group",
       linetype = "Obesity group")
save_figure(fig_interaction, "15_interaction_plot")

# The same odds ratio gives different changes in probability, depending on where
# a person starts. Delta-method 95% CIs for each change.
probability_change <- function(group, from, to) {
  grid <- tibble(years_working = years_reference, phys_activity = c(from, to),
                 obesity = factor(group, levels = levels(dat$obesity)))
  x <- model.matrix(delete.response(terms(m2)), grid)
  p <- plogis(drop(x %*% coef(m2)))
  gradient <- p[2] * (1 - p[2]) * x[2, ] - p[1] * (1 - p[1]) * x[1, ]
  se <- sqrt(drop(t(gradient) %*% vcov(m2) %*% gradient))
  change <- p[[2]] - p[[1]]
  tibble(obesity = group, from = from, to = to,
         probability_from = p[[1]], probability_to = p[[2]], change = change,
         conf.low = change - qnorm(0.975) * se,
         conf.high = change + qnorm(0.975) * se)
}
probability_changes <- expand_grid(
  group = levels(dat$obesity), from = c(2, 4, 6)
) |>
  pmap(\(group, from) probability_change(group, from, from + 2)) |>
  list_rbind()
probability_changes
save_table(probability_changes, "24_probability_changes")

# 8. Publish -------------------------------------------------------------------

package_versions <- tibble(
  package = c("R", packages),
  version = c(as.character(getRversion()),
              map_chr(packages, \(p) as.character(packageVersion(p))))
)
package_versions
save_table(package_versions, "25_package_versions")

writeLines(capture.output(sessionInfo()),
           here("outputs", "logistic", "session-info.txt"))

# The input file must be exactly as it was at the start
stopifnot(identical(unname(tools::md5sum(data_path)), checksum_before))
message("logistic.R finished. The input data file is unchanged.")
