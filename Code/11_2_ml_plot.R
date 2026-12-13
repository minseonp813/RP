# Figure 9: explicitly selected boosting CLAN results.
rm(list = ls())
suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(haven)
})

file_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (length(file_arg) == 1L) {
  project_dir <- dirname(normalizePath(sub("^--file=", "", file_arg)))
} else if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  project_dir <- dirname(rstudioapi::getSourceEditorContext()$path)
} else {
  project_dir <- getwd()
}
setwd(project_dir)
output_root <- Sys.getenv("ML_OUTPUT_ROOT",
                          if (Sys.getenv("ML_SMOKE") == "1") "results/ML_smoke" else "results")
run_metadata <- jsonlite::read_json(file.path(output_root, "ML/run_metadata.json"), simplifyVector = TRUE)
stopifnot(isTRUE(run_metadata$completed),
          identical(run_metadata$input_md5, unname(tools::md5sum("data/panel_individual.dta"))))
figure_dir <- file.path(output_root, "figures/ML")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

# Match the fifteen characteristics shown in the draft's Figure 9.
selection <- tibble::tribble(
  ~variable, ~panel, ~label, ~order,
  "mathscore_i", "A. Demographics and skills", "Math score", 1,
  "height_i", "A. Demographics and skills", "Height", 2,
  "malepair_01", "A. Demographics and skills", "Female with male partner", 3,
  "malepair_11", "A. Demographics and skills", "Male-male pair", 4,
  "outgoing_i", "A. Demographics and skills", "Outgoingness", 5,
  "inclass_popularity_i", "B. Friendship network", "In-degree", 1,
  "inclass_popularity_diff", "B. Friendship network", "In-degree difference", 2,
  "inclass_n_friends_i", "B. Friendship network", "Out-degree", 3,
  "inclass_n_diff", "B. Friendship network", "Out-degree difference", 4,
  "friendship_mutual", "B. Friendship network", "Mutual friendship", 5,
  "post", "C. Classroom environment", "Second wave", 1,
  "pblclass_horizontal_i", "C. Classroom environment", "Horizontal pedagogy", 2,
  "teacher_induce_i", "C. Classroom environment", "Participation encouraged", 3,
  "peer_reciprocal_i", "C. Classroom environment", "Reciprocal classmates", 4,
  "class_outcast_i", "C. Classroom environment", "Excluded classmates", 5
)

estimates <- read.csv(file.path(output_root, "tables/ML/clan_estimates.csv")) |>
  filter(outcome == "Ihat_ig", learner == "gbm", variable %in% selection$variable)
stopifnot(nrow(estimates) == nrow(selection), !anyDuplicated(estimates$variable),
          setequal(estimates$variable, selection$variable))

panel <- read_dta("data/panel_individual.dta") |>
  mutate(
    malepair_01 = as.numeric(male_i == 0 & male_j == 1),
    malepair_11 = as.numeric(male_i == 1 & male_j == 1),
    friendship_mutual = as.numeric(friendship == 2)
  )
sample_rows <- read.csv(file.path(output_root, "ML/analysis_sample.csv"))$row_id
stopifnot(length(sample_rows) > 1L, !anyDuplicated(sample_rows),
          all(is.finite(sample_rows)), all(sample_rows == as.integer(sample_rows)),
          all(sample_rows >= 1L & sample_rows <= nrow(panel)))
panel <- panel[sample_rows, ]
sample_sd <- vapply(selection$variable, function(v) sd(as.numeric(panel[[v]])), numeric(1))
stopifnot(all(is.finite(sample_sd)), all(sample_sd > 0))

plot_data <- selection |>
  left_join(estimates, by = "variable") |>
  mutate(
    sample_sd = sample_sd[match(variable, selection$variable)],
    sample_n = nrow(panel),
    # High effect scores mean less negative higher-CCEI coefficients. Preserve
    # less-aligned minus more-aligned, as defined in the Figure 9 note.
    estimate = difference / sample_sd,
    conf_low = low / sample_sd,
    conf_high = high / sample_sd,
    significant = p_adjusted < .05,
    panel = factor(panel, levels = unique(selection$panel))
  ) |>
  arrange(panel, order)
stopifnot(all(is.finite(as.matrix(plot_data[c("estimate", "conf_low", "conf_high", "p_adjusted")]))),
          all(plot_data$conf_low <= plot_data$conf_high),
          all(plot_data$p_adjusted >= 0 & plot_data$p_adjusted <= 1))
plot_data$plot_label <- factor(plot_data$label, levels = rev(plot_data$label))
write.csv(plot_data, file.path(figure_dir, "figure9_plot_data.csv"), row.names = FALSE)

limits <- c(floor(min(c(0, plot_data$conf_low)) * 4) / 4,
            ceiling(max(c(0, plot_data$conf_high)) * 4) / 4)
if (diff(limits) == 0) limits <- c(-.25, .25)
breaks <- pretty(limits, n = 5)
make_panel <- function(panel_name) {
  z <- filter(plot_data, as.character(panel) == panel_name) |>
    droplevels()
  ggplot(z, aes(estimate, plot_label)) +
    geom_vline(xintercept = 0, linewidth = .35, colour = "grey55") +
    geom_errorbar(aes(xmin = conf_low, xmax = conf_high), orientation = "y",
                  width = .16, linewidth = .55, colour = "grey35") +
    geom_point(aes(shape = significant, colour = significant), size = 2.8, stroke = .7) +
    scale_shape_manual(values = c(`TRUE` = 17, `FALSE` = 1), guide = "none") +
    scale_colour_manual(values = c(`TRUE` = "#2166AC", `FALSE` = "black"), guide = "none") +
    scale_x_continuous(breaks = breaks, limits = limits) +
    labs(title = panel_name,
         x = "Standardized difference: less aligned minus more aligned", y = NULL) +
    theme_minimal(base_size = 10) +
    theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
          axis.text.y = element_text(colour = "black"),
          plot.title = element_text(size = 11),
          axis.title.x = element_text(margin = margin(t = 8)),
          plot.margin = margin(8, 12, 6, 6))
}

panel_names <- levels(plot_data$panel)
file_names <- paste0("Figure_clan_selected_boosting_", c("demographics", "network", "classroom"), ".pdf")
plots <- lapply(panel_names, make_panel)
for (i in seq_along(plots)) {
  ggsave(file.path(figure_dir, file_names[i]), plots[[i]],
         width = 7.2, height = 3.4, device = cairo_pdf)
}
ggsave(file.path(figure_dir, "Figure9_boosting_preview.png"),
       cowplot::plot_grid(plotlist = plots, ncol = 1),
       width = 8, height = 10.5, dpi = 160, bg = "white")
print(select(plot_data, panel, label, learner, estimate, conf_low, conf_high, p_adjusted))
cat("Saved Figure 9 boosting panels under", figure_dir, "\n")

# Keep a readable companion to the plots and machine-readable exports.
md_table <- function(x) {
  c(paste0("| ", paste(names(x), collapse = " | "), " |"),
    paste0("| ", paste(rep("---", ncol(x)), collapse = " | "), " |"),
    apply(x, 1, function(z) paste0("| ", paste(z, collapse = " | "), " |")), "")
}
number <- function(x) formatC(x, digits = 3, format = "f")
p_text <- function(x) ifelse(x < .001, "<0.001", number(x))
gates <- read.csv(file.path(output_root, "tables/ML/gates_estimates.csv")) |>
  filter(learner == "gbm", outcome == "Ihat_ig")
extreme <- read.csv(file.path(output_root, "tables/ML/gates_extreme_difference.csv")) |>
  filter(learner == "gbm", outcome == "Ihat_ig")
blp <- read.csv(file.path(output_root, "tables/ML/blp_estimates.csv"))
all_extremes <- read.csv(file.path(output_root, "tables/ML/gates_extreme_difference.csv"))
criteria <- read.csv(file.path(output_root, "tables/ML/learner_criteria.csv"))
comparison <- blp |>
  filter(term == "d_ort") |>
  left_join(select(filter(blp, term == "S_ort"), learner, heterogeneity_p = p_adjusted), by = "learner") |>
  left_join(select(all_extremes, learner, extreme_p = p_adjusted), by = "learner") |>
  left_join(select(criteria, learner, selected), by = "learner") |>
  transmute(Learner = learner,
            `Average coefficient [95% CI]` = paste0(number(estimate), " [", number(low), ", ", number(high), "]"),
            `Average p` = p_text(p_adjusted), `BLP heterogeneity p` = p_text(heterogeneity_p),
            `GATES extreme p` = p_text(extreme_p), `Selected by criteria` = if_else(selected, "Yes", "No"))
gates_table <- gates |>
  transmute(Quintile = quintile, Estimate = number(estimate),
            `95% CI` = paste0("[", number(low), ", ", number(high), "]"),
            `Adjusted p` = p_text(p_adjusted))
clan_table <- plot_data |>
  transmute(Characteristic = label,
            `Less-aligned mean` = number(less_aligned_mean),
            `More-aligned mean` = number(more_aligned_mean),
            `Difference / SD` = number(estimate),
            `95% CI` = paste0("[", number(conf_low), ", ", number(conf_high), "]"),
            `Adjusted p` = p_text(p_adjusted))
report <- c("# Updated ML analysis and Figure 9", "",
  paste0("Analysis sample: **", nrow(panel), " member-waves**. The figure uses **boosting (gbm)** explicitly."), "",
  paste0("Repeated splits per learner: **", run_metadata$splits, "**; four learners.",
         if (isTRUE(run_metadata$pilot)) " **Pilot/smoke output.**" else " Full production run."), "",
  "## Specification", "",
  "The outcome is actual revealed-preference distance, with the placebo benchmark M included in the prediction models and in the final GATES/BLP regressions. The predictors omit the individual CCEI and signed CCEI gap that define relative rationality. Exact corner and midpoint choice shares are included as controls.", "",
  "Training and holdout samples keep whole classes together. CLAN comparisons use class-clustered inference. The estimates describe heterogeneity in the higher-CCEI association; relative rationality is not a randomized treatment.", "",
  "## Comparison across all four learners", "",
  md_table(comparison),
  "All p-values in this table use the sample-splitting adjustment. The BLP column tests the learned heterogeneity-score loading; the GATES column tests the quintile-5 minus quintile-1 coefficient difference.", "",
  paste0("The automated comparison selects **", paste(run_metadata$selected_learners, collapse = " and "),
         "**. Figure 9 reports boosting explicitly to keep its learner definition consistent with the draft."), "",
  "## Boosting: estimated higher-CCEI association by quintile", "",
  "Quintile 1 has the lowest predicted distance effect (predicted stronger alignment); quintile 5 has the highest (predicted weaker alignment). Estimates and intervals retain that predicted-score order.", "",
  md_table(gates_table),
  paste0("The quintile-5 minus quintile-1 coefficient difference is **", number(extreme$estimate),
         "**, with 95% interval [", number(extreme$low), ", ", number(extreme$high),
         "] and adjusted p ", p_text(extreme$p_adjusted), "."), "",
  "Contrasts are computed within each split and then aggregated. They need not equal the difference between the separately reported median coefficients or characteristic means.", "",
  if (extreme$p_adjusted >= .05)
    "**The extreme-quintile effect difference is not statistically distinguished from zero.** Characteristic differences between the learned score groups do not by themselves establish heterogeneity in the actual higher-CCEI association."
  else "The extreme-quintile effect difference is statistically distinguished from zero under this specification.", "",
  "## Figure 9: characteristics of the extreme quintiles", "",
  "The contrast is **less aligned minus more aligned**, divided by the characteristic's SD in the analysis sample. A negative difference means that the characteristic is higher in the predicted more-aligned group. Means use the analysis variables, including the canonical control imputation.", "",
  md_table(clan_table),
  "The adjusted p-values account for repeated sample splitting using the median one-sided p-value rule. They are not a separate multiple-characteristic adjustment. The reported intervals use the corresponding median-bound adjustment.", "",
  "## Files", "",
  "- [Figure 9 preview](../figures/ML/Figure9_boosting_preview.png)",
  "- [All CLAN estimates](../tables/ML/clan_estimates.csv)",
  "- [All GATES estimates](../tables/ML/gates_estimates.csv)",
  "- [BLP estimates](../tables/ML/blp_estimates.csv)",
  "- [Learner comparison](../tables/ML/learner_criteria.csv)",
  "- [Run settings and provenance](run_metadata.json)", "")
writeLines(report, file.path(output_root, "ML/results_summary.md"))

plot_metadata <- list(learner = "gbm", run_signature = run_metadata$signature,
  observations = nrow(panel), variables = selection$variable,
  contrast = "less aligned minus more aligned, divided by analysis-sample SD",
  source_md5 = if (length(file_arg) == 1L) unname(tools::md5sum(file.path(project_dir, basename(sub("^--file=", "", file_arg))))) else NA_character_,
  pdf_md5 = as.list(setNames(unname(tools::md5sum(file.path(figure_dir, file_names))), file_names)))
jsonlite::write_json(plot_metadata, file.path(figure_dir, "figure9_metadata.json"),
                     pretty = TRUE, auto_unbox = TRUE)

# Production figures follow the manuscript generators' local asset-copy convention.
if (!isTRUE(run_metadata$pilot) && identical(normalizePath(output_root), normalizePath("results"))) {
  validation <- jsonlite::read_json(file.path(output_root, "ML/validation.json"), simplifyVector = TRUE)
  stopifnot(isTRUE(validation$all_passed), identical(validation$signature, run_metadata$signature))
  draft_dir <- "../Overleaf/figures_2025"
  backup_dir <- file.path(output_root, "ML/previous_figure9")
  dir.create(backup_dir, recursive = TRUE, showWarnings = FALSE)
  for (name in file_names) {
    destination <- file.path(draft_dir, name)
    if (file.exists(destination)) {
      hash <- unname(tools::md5sum(destination))
      backup <- file.path(backup_dir, paste0(tools::file_path_sans_ext(name), "_", hash, ".pdf"))
      if (!file.exists(backup)) stopifnot(file.copy(destination, backup))
    }
    stopifnot(file.copy(file.path(figure_dir, name), destination, overwrite = TRUE))
  }
  cat("Updated the three Figure 9 manuscript panels; previous PDFs retained under", backup_dir, "\n")
}
