# linear.R
# Multiple linear regression of quality of life (Dataset 1), in RREAAAPP order
#
# Group members:
#   Abdul Baith bin Shaidan (24203201)
#   Nurul Shifa binti Ramli (24305054)
#   Syazwan Hazim bin Abd Ghani (24203218)
#   Muhammad Shazwan bin Mohd Shukri (24203263)
#
# Input : datasets/dataset1_linear.csv (never changed by this script)
# Output: outputs/linear/ (tables as CSV, figures as PNG, session-info.txt)
#
# Run the whole script from the project folder:
#   Terminal: Rscript linear.R
#   Console : source("linear.R")

# Setup ------------------------------------------------------------------------

# Install once, in the Console, not in this script:
# install.packages(c("tidyverse", "here", "gtsummary", "broom", "broom.helpers",
#                    "car", "performance", "lmtest"))

packages <- c("tidyverse", "here", "gtsummary", "broom", "broom.helpers",
              "car", "performance", "lmtest")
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
library(lmtest)

# Stop early if R was started in the wrong folder
if (!file.exists(here("datasets", "dataset1_linear.csv"))) {
  stop("Wrong project root: ", here(), ". Open the project folder first.")
}

dir.create(here("outputs", "linear", "tables"),
           recursive = TRUE, showWarnings = FALSE)
dir.create(here("outputs", "linear", "figures"),
           recursive = TRUE, showWarnings = FALSE)

save_table <- function(x, name) {
  write_csv(x, here("outputs", "linear", "tables", paste0(name, ".csv")))
}

save_figure <- function(plot, name, width = 7, height = 4.5) {
  ggsave(here("outputs", "linear", "figures", paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = "white")
  if (interactive()) print(plot)
}

theme_set(
  theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(), legend.position = "top")
)

# Each group keeps one colour, and one line type, in every figure
group_colours <- c("not obese" = "#257de0", "obese" = "#f47230")
group_lines   <- c("not obese" = "solid", "obese" = "longdash")

axis_labels <- c(
  qol           = "Quality of life score (0-100 points)",
  years_working = "Years worked (years)",
  phys_activity = "Physical activity score (0-10 points)"
)

# 1. Reason --------------------------------------------------------------------

# Question: does obesity modify the association between physical activity and
#   quality of life, after adjusting for years worked?
# Observation unit: one simulated person (one row).
# Null hypothesis: the coefficient of phys_activity:obesity is 0, so the
#   activity slope is the same in both groups.
# Model: qol is a continuous score, so multiple linear regression is used.

# 2. Read ----------------------------------------------------------------------

data_path <- here("datasets", "dataset1_linear.csv")
checksum_before <- unname(tools::md5sum(data_path))

raw <- read_csv(
  data_path,
  col_types = cols(
    qol = col_double(),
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
    "qol outside 0-100",
    "years_working outside 0-40",
    "phys_activity outside 0-10",
    "obesity codes other than 'obese' / 'not obese'",
    "Distinct qol values (a continuous score has many)"
  ),
  result = c(
    nrow(raw),
    ncol(raw),
    sum(is.na(raw)),
    sum(duplicated(raw)),
    sum(!between(raw$qol, 0, 100)),
    sum(!between(raw$years_working, 0, 40)),
    sum(!between(raw$phys_activity, 0, 10)),
    sum(!raw$obesity %in% c("not obese", "obese")),
    n_distinct(raw$qol)
  )
)
data_checks
save_table(data_checks, "01_data_checks")

# record = row number in the CSV, used to trace influential records
dat <- raw |>
  mutate(
    record  = row_number(),
    obesity = factor(obesity, levels = c("not obese", "obese"))
  )

# 3. Explore -------------------------------------------------------------------

summarise_continuous <- function(data) {
  data |>
    pivot_longer(c(qol, years_working, phys_activity),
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
  dat |>
    arrange(obesity) |>
    mutate(group = as.character(obesity)) |>
    summarise_continuous()
) |>
  mutate(across(mean:max, \(x) round(x, 2)))
summary_continuous
save_table(summary_continuous, "02_summary_continuous")

summary_categorical <- dat |>
  count(obesity) |>
  mutate(percent = round(100 * n / sum(n), 1))
summary_categorical
save_table(summary_categorical, "03_summary_categorical")

correlation_matrix <- dat |>
  select(qol, years_working, phys_activity) |>
  cor(method = "pearson")
correlation_table <- correlation_matrix |>
  round(3) |>
  as_tibble(rownames = "variable")
correlation_table
save_table(correlation_table, "04_correlation_matrix")

dat_long <- dat |>
  pivot_longer(c(qol, years_working, phys_activity),
               names_to = "variable", values_to = "value") |>
  mutate(variable = factor(variable, levels = names(axis_labels),
                           labels = axis_labels))

fig_histograms <- ggplot(dat_long, aes(value)) +
  geom_histogram(bins = 25, fill = "grey55", colour = "white") +
  facet_wrap(~variable, scales = "free", strip.position = "bottom",
             labeller = label_wrap_gen(24)) +
  labs(x = NULL, y = "Number of people") +
  theme(strip.placement = "outside")
save_figure(fig_histograms, "01_histograms", width = 9, height = 3.8)

fig_boxplots <- ggplot(dat_long, aes(obesity, value, fill = obesity)) +
  geom_boxplot(width = 0.55, alpha = 0.75, show.legend = FALSE) +
  facet_wrap(~variable, scales = "free_y", strip.position = "left",
             labeller = label_wrap_gen(24)) +
  scale_fill_manual(values = group_colours) +
  labs(x = "Obesity group", y = NULL) +
  theme(strip.placement = "outside")
save_figure(fig_boxplots, "02_boxplots_by_obesity", width = 9, height = 4)

scatter_pair <- function(x, y) {
  ggplot(dat, aes(.data[[x]], .data[[y]])) +
    geom_point(alpha = 0.35, colour = "grey30") +
    geom_smooth(method = "loess", formula = y ~ x, colour = "black",
                linewidth = 0.8) +
    labs(x = axis_labels[[x]], y = axis_labels[[y]])
}
fig_scatter_activity <- scatter_pair("phys_activity", "qol")
fig_scatter_years    <- scatter_pair("years_working", "qol")
fig_scatter_covars   <- scatter_pair("years_working", "phys_activity")
save_figure(fig_scatter_activity, "03_scatter_qol_activity")
save_figure(fig_scatter_years, "04_scatter_qol_years")
save_figure(fig_scatter_covars, "05_scatter_activity_years")

fig_scatter_group <- ggplot(
  dat, aes(phys_activity, qol, colour = obesity, linetype = obesity)
) +
  geom_point(alpha = 0.45) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 1) +
  scale_colour_manual(values = group_colours) +
  scale_linetype_manual(values = group_lines) +
  labs(x = axis_labels[["phys_activity"]], y = axis_labels[["qol"]],
       colour = "Obesity group", linetype = "Obesity group")
save_figure(fig_scatter_group, "06_scatter_qol_activity_by_obesity")

fig_bar <- ggplot(summary_categorical, aes(obesity, n, fill = obesity)) +
  geom_col(width = 0.5, show.legend = FALSE) +
  geom_text(aes(label = paste0(n, " (", percent, "%)")), vjust = -0.5) +
  scale_fill_manual(values = group_colours) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Obesity group", y = "Number of people")
save_figure(fig_bar, "07_bar_obesity", width = 5, height = 4)

# 4. Assume --------------------------------------------------------------------

# Checked before fitting: completeness, coding, ranges, and the shape of the
#   qol-activity and qol-years relationships (Read and Explore above).
# Judged from the design: independence. Each row was generated separately, with
#   no clusters and no repeated measures.
# Needs fitted values or residuals, so checked in Assess: linearity after
#   adjustment, normality of residuals, constant error variance, influence.

# 5. Apply ---------------------------------------------------------------------

m1 <- lm(qol ~ years_working + phys_activity + obesity, data = dat)
m2 <- lm(qol ~ years_working + phys_activity + obesity +
           phys_activity:obesity, data = dat)
models <- list(M1 = m1, M2 = m2)

# The partial F-test is valid only if both models use the same rows
stopifnot(identical(rownames(model.frame(m1)), rownames(model.frame(m2))))

coefficients_all <- models |>
  map(\(m) tidy(m, conf.int = TRUE)) |>
  list_rbind(names_to = "model")
coefficients_all
save_table(coefficients_all, "05_coefficients_m1_m2")

# H0: the phys_activity:obesity coefficient is 0
f_test <- anova(m1, m2)
partial_f <- tibble(
  comparison  = "M2 vs M1",
  df1         = f_test$Df[2],
  df2         = f_test$Res.Df[2],
  f_statistic = f_test$F[2],
  p_value     = f_test$`Pr(>F)`[2]
)
partial_f
save_table(partial_f, "06_partial_f_test")

model_fit <- compare_performance(
  m1, m2, metrics = c("AIC", "BIC", "R2", "R2_adj", "RMSE")
) |>
  as_tibble() |>
  mutate(Name = names(models)) |>
  select(-any_of("Model"))
model_fit
save_table(model_fit, "07_model_fit")

# 6. Assess --------------------------------------------------------------------

# Residuals, fitted values and influence measures for every record
diagnostics <- models |>
  map(\(m) {
    augment(m, data = dat) |>
      mutate(student_resid = rstudent(m))
  }) |>
  list_rbind(names_to = "model")

fig_resid_fitted <- ggplot(diagnostics, aes(.fitted, .resid)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_point(alpha = 0.35, colour = "grey30") +
  geom_smooth(method = "loess", formula = y ~ x, colour = "black",
              linewidth = 0.8) +
  facet_wrap(~model) +
  labs(x = "Fitted quality of life (points)", y = "Residual (points)")
save_figure(fig_resid_fitted, "08_residuals_vs_fitted", width = 8, height = 4)

fig_qq <- ggplot(diagnostics, aes(sample = .std.resid)) +
  geom_qq_line(colour = "grey50") +
  geom_qq(alpha = 0.4, colour = "grey30") +
  facet_wrap(~model) +
  labs(x = "Theoretical normal quantile", y = "Standardised residual")
save_figure(fig_qq, "09_qq_plot", width = 8, height = 4)

fig_scale_location <- ggplot(
  diagnostics, aes(.fitted, sqrt(abs(.std.resid)))
) +
  geom_point(alpha = 0.35, colour = "grey30") +
  geom_smooth(method = "loess", formula = y ~ x, colour = "black",
              linewidth = 0.8) +
  facet_wrap(~model) +
  labs(x = "Fitted quality of life (points)",
       y = "Square root of |standardised residual|")
save_figure(fig_scale_location, "10_scale_location", width = 8, height = 4)

# Linearity in each continuous covariate, after adjustment (M2)
fig_resid_covariates <- diagnostics |>
  filter(model == "M2") |>
  pivot_longer(c(phys_activity, years_working),
               names_to = "covariate", values_to = "value") |>
  mutate(covariate = axis_labels[covariate]) |>
  ggplot(aes(value, .resid)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_point(alpha = 0.35, colour = "grey30") +
  geom_smooth(method = "loess", formula = y ~ x, colour = "black",
              linewidth = 0.8) +
  facet_wrap(~covariate, scales = "free_x", strip.position = "bottom") +
  labs(x = NULL, y = "Residual from M2 (points)") +
  theme(strip.placement = "outside")
save_figure(fig_resid_covariates, "11_residuals_vs_covariates",
            width = 8, height = 4)

# Formal tests support the plots. They do not replace them.
check_assumptions <- function(m) {
  curved <- update(m, . ~ . + I(years_working^2) + I(phys_activity^2))
  linearity <- anova(m, curved)
  normality <- shapiro.test(residuals(m))
  variance  <- bptest(m)
  order     <- dwtest(m, alternative = "two.sided")
  tibble(
    assumption = c("Linearity", "Normality of residuals",
                   "Constant error variance", "Independence (row order)"),
    test = c("F-test for added squared terms", "Shapiro-Wilk",
             "Breusch-Pagan", "Durbin-Watson"),
    statistic = c(linearity$F[2], normality$statistic,
                  variance$statistic, order$statistic),
    p_value = c(linearity$`Pr(>F)`[2], normality$p.value,
                variance$p.value, order$p.value)
  )
}
assumption_tests <- models |>
  map(check_assumptions) |>
  list_rbind(names_to = "model")
assumption_tests
save_table(assumption_tests, "08_assumption_tests")

# Overlap between covariates. M1 only: an interaction term is always correlated
# with its own main effects, so VIFs from M2 would mislead.
vif_m1 <- enframe(vif(m1), name = "term", value = "vif")
vif_m1
save_table(vif_m1, "09_vif_m1")

# Screening rules. A flag means "look at this record", not "delete it".
#   Cook's distance > 4/n, |DFBETAS| > 2/sqrt(n), leverage > 2p/n,
#   |studentised residual| > 3 (p = number of coefficients)
n_obs <- nrow(dat)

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
    flag_residual = abs(student_resid) > 3
  ) |>
  select(model, record, qol, years_working, phys_activity, obesity,
         fitted = .fitted, residual = .resid, student_resid,
         cooks_distance = .cooksd, max_abs_dfbetas, leverage = .hat,
         starts_with("flag_"))

influence_counts <- influence_all |>
  summarise(
    across(starts_with("flag_"), sum),
    max_cooks_distance = max(cooks_distance),
    max_abs_dfbetas = max(max_abs_dfbetas),
    max_leverage = max(leverage),
    .by = model
  )
influence_counts
save_table(influence_counts, "10_influence_counts")

influence_flagged <- influence_all |>
  filter(if_any(starts_with("flag_"))) |>
  arrange(model, desc(cooks_distance))
influence_flagged
save_table(influence_flagged, "11_influence_flagged_records")

label_top <- function(data, column, k = 2) {
  slice_max(data, {{ column }}, n = k, by = model)
}

fig_cook <- ggplot(influence_all, aes(record, cooks_distance)) +
  geom_segment(aes(xend = record, yend = 0), colour = "grey40") +
  geom_hline(yintercept = 4 / n_obs, linetype = "dashed") +
  geom_text(data = label_top(influence_all, cooks_distance),
            aes(label = record), vjust = -0.5, size = 3.3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  facet_wrap(~model) +
  labs(x = "Record (row number)", y = "Cook's distance")
save_figure(fig_cook, "12_cooks_distance", width = 8, height = 4)

leverage_cutoffs <- tibble(
  model  = names(models),
  cutoff = 2 * map_int(models, \(m) length(coef(m))) / n_obs
)
fig_leverage <- ggplot(influence_all, aes(leverage, student_resid)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_hline(yintercept = c(-3, 3), linetype = "dashed", colour = "grey50") +
  geom_vline(data = leverage_cutoffs, aes(xintercept = cutoff),
             linetype = "dashed", colour = "grey50") +
  geom_point(aes(colour = obesity), alpha = 0.6) +
  scale_colour_manual(values = group_colours) +
  facet_wrap(~model) +
  labs(x = "Leverage", y = "Studentised residual", colour = "Obesity group")
save_figure(fig_leverage, "13_leverage_residuals", width = 8, height = 4.4)

fig_dfbetas <- dfbetas_long |>
  filter(model == "M2", term != "(Intercept)") |>
  ggplot(aes(record, dfbetas)) +
  geom_segment(aes(xend = record, yend = 0), colour = "grey40") +
  geom_hline(yintercept = c(-1, 1) * 2 / sqrt(n_obs), linetype = "dashed") +
  facet_wrap(~term) +
  labs(x = "Record (row number)", y = "DFBETAS (M2)")
save_figure(fig_dfbetas, "14_dfbetas_m2", width = 8, height = 5)

# Sensitivity analysis: does the answer depend on a few records, or on the
# constant-variance assumption? The main results always keep all records.
tidy_robust <- function(m) {
  robust_vcov <- hccm(m, type = "hc3")
  ci <- coefci(m, vcov. = robust_vcov)
  tidy(coeftest(m, vcov. = robust_vcov)) |>
    mutate(conf.low = ci[, 1], conf.high = ci[, 2])
}

refit_without <- function(m, name, rule) {
  drop <- influence_all |>
    filter(model == name) |>
    filter({{ rule }}) |>
    pull(record)
  update(m, data = filter(dat, !record %in% drop))
}

sensitivity <- imap(models, \(m, name) {
  fits <- list(
    "Without Cook's distance > 4/n" =
      refit_without(m, name, flag_cook),
    "Without records flagged by Cook, DFBETAS and leverage" =
      refit_without(m, name, flag_cook & flag_dfbetas & flag_leverage),
    "Without |studentised residual| > 3" =
      refit_without(m, name, flag_residual)
  )
  bind_rows(
    tidy(m, conf.int = TRUE) |>
      mutate(analysis = "All records (main result)", n = nobs(m)),
    tidy_robust(m) |>
      mutate(analysis = "All records, HC3 robust SE", n = nobs(m)),
    imap(fits, \(fit, label) {
      tidy(fit, conf.int = TRUE) |> mutate(analysis = label, n = nobs(fit))
    }) |> list_rbind()
  )
}) |>
  list_rbind(names_to = "model") |>
  select(model, analysis, n, term, estimate, std.error,
         conf.low, conf.high, p.value)
save_table(sensitivity, "12_sensitivity_all_terms")

interaction_term <- "phys_activity:obesityobese"
sensitivity_interaction <- sensitivity |>
  filter(term == interaction_term) |>
  mutate(change_percent =
           100 * (estimate - estimate[1]) / abs(estimate[1])) |>
  select(-model, -term)
sensitivity_interaction
save_table(sensitivity_interaction, "13_sensitivity_interaction")

# 7. Present -------------------------------------------------------------------

term_labels <- list(
  years_working ~ "Years worked (per year)",
  phys_activity ~ "Physical activity (per point)",
  obesity ~ "Obesity"
)

present_model <- function(m) {
  tbl_regression(
    m,
    intercept = TRUE,
    label = term_labels,
    estimate_fun = label_style_number(digits = 2),
    pvalue_fun = label_style_pvalue(digits = 3)
  ) |>
    modify_column_unhide(std.error) |>
    modify_fmt_fun(std.error ~ label_style_number(digits = 2)) |>
    add_glance_table(
      include = c(nobs, r.squared, adj.r.squared, statistic, p.value),
      label = list(
        nobs ~ "Sample size",
        r.squared ~ "R²",
        adj.r.squared ~ "Adjusted R²",
        statistic ~ "Overall F-statistic",
        p.value ~ "p-value for overall F"
      )
    )
}

table_models <- tbl_merge(
  list(present_model(m1), present_model(m2)),
  tab_spanner = c("**M1: main effects**", "**M2: with interaction**"),
  quiet = TRUE
) |>
  # Keep the fit statistics below the M2 interaction rows
  modify_table_body(\(x) arrange(x, row_type == "glance_statistic"))

comparison_csv <- as_tibble(table_models, col_labels = FALSE) |>
  set_names(c("characteristic",
              paste("M1", c("estimate", "se", "ci_95", "p_value"), sep = "_"),
              paste("M2", c("estimate", "se", "ci_95", "p_value"), sep = "_")))
save_table(comparison_csv, "14_model_comparison")

# Estimate, SE, CI and p-value for a weighted sum of coefficients
combine_coefs <- function(m, weights, label) {
  w <- set_names(rep(0, length(coef(m))), names(coef(m)))
  w[names(weights)] <- weights
  estimate <- sum(w * coef(m))
  se <- sqrt(drop(t(w) %*% vcov(m) %*% w))
  margin <- qt(0.975, df.residual(m)) * se
  tibble(
    quantity = label, estimate = estimate, std.error = se,
    conf.low = estimate - margin, conf.high = estimate + margin,
    p.value = 2 * pt(-abs(estimate / se), df.residual(m))
  )
}

activity_slopes <- bind_rows(
  combine_coefs(m2, c(phys_activity = 1), "Slope, not obese"),
  combine_coefs(m2, set_names(c(1, 1), c("phys_activity", interaction_term)),
                "Slope, obese"),
  combine_coefs(m2, set_names(1, interaction_term),
                "Difference in slopes (interaction)")
)
activity_slopes
save_table(activity_slopes, "15_activity_slopes")

# Obese minus not obese, at chosen activity scores
obesity_contrasts <- c(0, 2.5, 5, 7.5) |>
  map(\(a) {
    combine_coefs(m2, set_names(c(1, a), c("obesityobese", interaction_term)),
                  "Obese minus not obese") |>
      mutate(phys_activity = a, .before = 1)
  }) |>
  list_rbind()
obesity_contrasts
save_table(obesity_contrasts, "16_obesity_contrasts")

# Predicted means over the activity range seen in each group, with years worked
# held at the sample mean in both groups
years_reference <- round(mean(dat$years_working), 1)

prediction_grid <- dat |>
  reframe(
    phys_activity = seq(min(phys_activity), max(phys_activity),
                        length.out = 100),
    .by = obesity
  ) |>
  mutate(years_working = years_reference)

predictions <- prediction_grid |>
  bind_cols(as_tibble(
    predict(m2, newdata = prediction_grid, interval = "confidence")
  )) |>
  rename(predicted_qol = fit, conf.low = lwr, conf.high = upr)
save_table(predictions, "17_predicted_qol")

fig_interaction <- ggplot(
  predictions,
  aes(phys_activity, predicted_qol, colour = obesity, fill = obesity,
      linetype = obesity)
) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha = 0.18, colour = NA) +
  geom_line(linewidth = 1) +
  scale_colour_manual(values = group_colours) +
  scale_fill_manual(values = group_colours) +
  scale_linetype_manual(values = group_lines) +
  scale_x_continuous(breaks = seq(0, 10, 2), limits = c(0, 10)) +
  labs(x = axis_labels[["phys_activity"]],
       y = "Predicted mean quality of life (points)",
       colour = "Obesity group", fill = "Obesity group",
       linetype = "Obesity group")
save_figure(fig_interaction, "15_interaction_plot")

# 8. Publish -------------------------------------------------------------------

package_versions <- tibble(
  package = c("R", packages),
  version = c(as.character(getRversion()),
              map_chr(packages, \(p) as.character(packageVersion(p))))
)
package_versions
save_table(package_versions, "18_package_versions")

writeLines(capture.output(sessionInfo()),
           here("outputs", "linear", "session-info.txt"))

# The input file must be exactly as it was at the start
stopifnot(identical(unname(tools::md5sum(data_path)), checksum_before))
message("linear.R finished. The input data file is unchanged.")
