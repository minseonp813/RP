#!/usr/bin/env Rscript
suppressPackageStartupMessages({library(dplyr); library(ggplot2)})
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
root <- dirname(normalizePath(script))
read_output <- function(name) read.csv(file.path(root, "outputs", paste0(name, ".csv")), stringsAsFactors = FALSE)
summary <- read_output("model_summary")
coefficients <- read_output("coefficients")
curves <- read_output("cv_curves")
samples <- read_output("sample_summary")
dictionary <- read.csv(file.path(root, "data/variable_dictionary.csv"), stringsAsFactors = FALSE)
orientation_labels <- c(higher_ccei = "Predictors indexed to higher CCEI",
                        higher_precision = "Predictors indexed to higher precision")
rule_labels <- c(lambda_min = "Minimum CV error", lambda_1se = "One-standard-error rule")
coefficients <- left_join(coefficients, select(dictionary, variable, label), by = "variable")
dir.create(file.path(root, "figures"), showWarnings = FALSE)
theme_set(theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank()))

selected <- filter(coefficients, rule == "lambda_min", selected)
variable_order <- selected |>
  group_by(variable, label) |>
  summarise(importance = max(abs(standardized_coefficient)), .groups = "drop") |>
  arrange(importance)
plot_data <- filter(coefficients, rule == "lambda_min", variable %in% variable_order$variable) |>
  mutate(label = factor(label, levels = variable_order$label),
         orientation = factor(orientation, levels = names(orientation_labels), labels = orientation_labels))
coefficient_plot <- ggplot(plot_data, aes(standardized_coefficient, label)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_col(aes(fill = standardized_coefficient >= 0), width = .65) +
  scale_fill_manual(values = c(`TRUE` = "#3274a1", `FALSE` = "#b25b42"), guide = "none") +
  facet_wrap(~orientation, nrow = 1) +
  labs(title = "Lasso coefficients for pair-wave phi",
       subtitle = "Both panels use the same phi outcome, with predictors indexed to different members. Minimum-error fits.",
       x = "Lasso coefficient: change in pair-wave phi per one predictor SD", y = NULL)
ggsave(file.path(root, "figures/coefficients.png"), coefficient_plot,
       width = 13, height = max(6, .28 * nrow(variable_order) + 1.7), dpi = 160, bg = "white")

curve_data <- curves |>
  mutate(orientation = factor(orientation, levels = names(orientation_labels), labels = orientation_labels))
penalties <- summary |>
  mutate(orientation = factor(orientation, levels = names(orientation_labels), labels = orientation_labels),
         rule = factor(rule, levels = names(rule_labels), labels = rule_labels))
cv_plot <- ggplot(curve_data, aes(lambda, cvm)) +
  geom_ribbon(aes(ymin = cvm - cvse, ymax = cvm + cvse), fill = "#dce8ef") +
  geom_line(colour = "#3274a1") +
  geom_vline(data = penalties, aes(xintercept = lambda, linetype = rule), colour = "#9f4d35") +
  scale_x_log10() + facet_wrap(~orientation, nrow = 1) +
  labs(x = "Penalty lambda (log scale)", y = "Class-grouped CV mean squared error",
       linetype = NULL, title = "The CV minimum lies on a relatively flat error curve") +
  theme(legend.position = "bottom")
ggsave(file.path(root, "figures/cv_curves.png"), cv_plot, width = 10, height = 4.5, dpi = 160, bg = "white")

number <- function(x, digits = 3) ifelse(is.na(x), "—", formatC(x, digits = digits, format = "f"))
md_table <- function(x) {
  x[] <- lapply(x, function(z) gsub("|", "\\|", ifelse(is.na(z), "—", as.character(z)), fixed = TRUE))
  c(paste0("| ", paste(names(x), collapse = " | "), " |"),
    paste0("| ", paste(rep("---", ncol(x)), collapse = " | "), " |"),
    apply(x, 1, function(z) paste0("| ", paste(z, collapse = " | "), " |")), "")
}
coefficient_table <- function(orientation) {
  z <- filter(coefficients, .data$orientation == .env$orientation, rule == "lambda_min", selected) |>
    arrange(desc(abs(standardized_coefficient)))
  one_se <- filter(coefficients, .data$orientation == .env$orientation, rule == "lambda_1se")
  z |>
    mutate(one_se_frequency = one_se$selection_frequency[match(variable, one_se$variable)]) |>
    transmute(Characteristic = label,
              `Coefficient per SD` = number(standardized_coefficient, 4),
              `Selected across CV assignments: min` = paste0(number(100 * selection_frequency, 0), "%"),
              `Selected across CV assignments: 1SE` = paste0(number(100 * one_se_frequency, 0), "%"))
}

primary <- filter(summary, orientation == "higher_ccei", rule == "lambda_min")
sensitivity <- filter(summary, orientation == "higher_precision", rule == "lambda_min")
performance <- summary |>
  transmute(Representation = unname(orientation_labels[orientation]),
            Penalty = unname(rule_labels[rule]), `Selected characteristics` = n_selected,
            `Held-out RMSE` = number(nested_rmse),
            `R2 versus mean baseline` = number(r2_mean_baseline, 4))
sample <- samples[samples$orientation == "higher_ccei", ]
md <- c("# Which characteristics explain estimated transparency?", "",
  "**There is one phi per pair-wave.** Both specifications use exactly the same pair-wave outcome. The panel headings describe how the member-level predictors are indexed. The plotted bars are lasso coefficients explaining pair-wave phi.", "",
  "For example, the higher-CCEI specification includes the higher-CCEI member's math score and her math-score difference from her partner. The sensitivity specification uses the higher-estimated-precision member for those same predictor definitions. This changes the right-hand side of the regression while retaining the same phi on the left-hand side.", "",
  "**The 46 characteristics show little reliable predictive power for estimated phi in this exercise.** The minimum-error lasso selects a small set, but the full-sample one-standard-error fit selects none of the 46 substantive characteristics, and prediction in held-out classes does not beat a training-mean baseline.", "",
  "## Main results", "",
  md_table(performance),
  "The outcome is jointly estimated pair-wave phi. A negative predictive R2 means worse prediction than assigning every held-out pair-wave the mean phi from its training sample. These are nested, class-held-out results, rather than the fit to the same observations used to choose coefficients.", "",
  "The comparison to a missing-indicator-only baseline is slightly more favorable for the minimum-error fits, but neither fit beats the simpler mean baseline. Full metrics are in [model_summary.csv](outputs/model_summary.csv).", "",
  "## Higher-CCEI representation: exploratory selections", "",
  "Own characteristics refer to the higher-CCEI member; differences are her value minus her partner's. A positive coefficient predicts a larger estimated phi. The coefficients below use the minimum-error penalty and express changes in phi per one SD of the characteristic.", "",
  md_table(coefficient_table("higher_ccei")),
  "These are regularized predictive coefficients, not significance tests or causal effects. The frequencies show how often each variable is selected when the CV folds are reassigned 50 times on the same dataset. They do not measure stability to new samples or give an inclusion probability. All 46 coefficients are in [coefficients.csv](outputs/coefficients.csv).", "",
  "![Minimum-error lasso coefficients](figures/coefficients.png)", "",
  "## Sensitivity: higher jointly estimated precision", "",
  paste0("Anchoring the features on the member with higher jointly estimated precision selects ", sensitivity$n_selected,
         " characteristics at the minimum-error penalty. The full-sample one-standard-error fit again selects none of the 46 substantive characteristics. Its held-out predictive R2 versus the mean baseline is ", number(sensitivity$r2_mean_baseline, 4), "."), "",
  md_table(coefficient_table("higher_precision")),
  "The two member rankings disagree in about 30% of usable pair-waves without CCEI ties. This sensitivity representation also uses another parameter from the same joint estimation as phi, so it is not an independent validation of the structural model.", "",
  "## Sample and mapping of the 46 characteristics", "",
  paste0("- **", sample$reported_phi, " pair-waves**, **", sample$valid_pairs, " pairs**, and **", sample$classes, " classes** have reported phi."),
  paste0("- Exclude **", sample$missing_phi, "** flat cases with missing `phi_hat`; retain the valid estimates at zero and one."),
  paste0("- **", sample$lower_bound + sample$upper_bound, " estimates (", number(100 * (sample$lower_bound + sample$upper_bound) / sample$reported_phi, 1), "%)** are at or near an endpoint."),
  paste0("- In **", sample$tied_orientation_reported, " CCEI ties**, average both oriented member rows. Own values become pair averages, signed gaps become zero, and directional gender indicators can equal one half."),
  paste0("- **", sample$any_feature_missing_reported, " pair-waves** have some missing survey information. Imputation uses training-fold medians. Six deduplicated missing indicators enter as unpenalized technical controls; the substantive selection set remains the 46 characteristics."), "",
  "The selection set includes wave, math, height, personality, gender composition, friendship/network measures, and classroom/peer perceptions. [Variable definitions](data/variable_dictionary.csv).", "",
  "## How the penalties and prediction were chosen", "",
  "Gaussian lasso uses the original phi scale, standardized predictors, and an intercept. Ten-fold CV keeps whole classes together. The minimum-error penalty minimizes validation MSE; the one-standard-error rule chooses the largest penalty whose error is within one SE of that minimum.", "",
  "Prediction uses ten outer class folds, with five inner class folds choosing the penalty. Imputation medians, standardization, baseline means, and coefficients are estimated using the relevant training observations. No class fixed effects are included: class context is part of the question, and held-out classes have no estimable fixed effect from the training sample.", "",
  "![Cross-validation error curves](figures/cv_curves.png)", "",
  "## Interpretation and limits", "",
  "Phi is the elasticity of the collective weight ratio with respect to the precision ratio. A larger phi means stronger responsiveness to relative rationality; the realized weight advantage also depends on the members' precision gap.", "",
  "This exercise predicts **estimated phi**, using point estimates from a five-parameter joint fit. It does not propagate first-stage estimation uncertainty. The large endpoint mass and the excluded flat cases limit what can be inferred about latent deliberative transparency. The stored fixed-nuisance slice is not a genuine profile likelihood and is not used as a precision weight.", "",
  "The selected minimum-error variables provide exploratory leads. With no held-out gain over the mean baseline and no substantive variables in the one-standard-error fits, these results do not establish that the selected survey characteristics reliably explain transparency or mediate rationality's effect.", "",
  "## Files", "",
  "- [Reproduce the analysis and read the design](README.md)",
  "- [All coefficients and selection frequencies](outputs/coefficients.csv)",
  "- [Nested prediction metrics](outputs/model_summary.csv)",
  "- [Held-out predictions](outputs/nested_predictions.csv)",
  "- [CV fold audits](outputs/fold_audit.csv)",
  "- [Run settings and provenance](outputs/run_metadata.json)",
  "- [Validation results](outputs/validation.json)", "")
writeLines(md, file.path(root, "report.md"))
cat("Wrote report.md and the two figures.\n")
