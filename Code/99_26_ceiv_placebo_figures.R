# Review Figures 6--7 with the mean CEIV placebo benchmark. No draft asset copies.
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
code_dir <- if (length(script)) dirname(normalizePath(script)) else getwd()
.libPaths(c(file.path(code_dir, ".R-library"), .libPaths()))
suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(ggplot2)
  library(cowplot)
})
source(file.path(code_dir, "programs/category_mean_summary.R"))
source(file.path(code_dir, "programs/plot_collective_ame.R"))
out <- file.path(code_dir, "results/collective_quality/ceiv_placebo_review")
panels <- file.path(out, "panels")
dir.create(panels, recursive = TRUE, showWarnings = FALSE)
d <- read_dta(file.path(code_dir, "data/collective_analysis_sample.dta"))
b <- read.csv(file.path(code_dir, "CEIV_calculation/results/placebo/ceiv_placebo_mean.csv"),
              colClasses = c(group_id = "character"))
key <- function(x) paste(x$group_id, x$post, sep = "|")
stopifnot(nrow(d) == 1304L, nrow(b) == 1304L, !anyDuplicated(key(d)),
          !anyDuplicated(key(b)), all(b$n_donors == 651L), setequal(key(d), key(b)))
d$ceiv_placebo_mean <- b$ceiv_placebo_mean[match(key(d), key(b))]
# Retain the paper's reported actual CEIV; the donor average uses full precision.
d$ceiv_adjusted <- d$ceiv_g - d$ceiv_placebo_mean
stopifnot(all(is.finite(d$ceiv_adjusted)), n_distinct(d$class_fe) == 64L,
          n_distinct(d$group_id) == 652L,
          all(d$joint_category == 1L + (d$ccei_g >= 1 - 1e-9) + 2L * d$ceiv_at1))
pooled_median <- median(c(d$ccei_max, d$ccei_min))
stopifnot(all(d$pair_category == (d$ccei_max > pooled_median) + (d$ccei_min > pooled_median)),
          identical(as.integer(table(d$pair_category)), c(348L, 608L, 348L)))
d$pair_category <- factor(d$pair_category, levels = 0:2,
                          labels = c("Low-Low", "Low-High", "High-High"))
paper_theme <- theme_minimal(base_size = 14) +
  theme(panel.grid.minor = element_blank(), plot.background = element_rect(fill = "white", colour = NA))
sig_mark <- function(p) ifelse(p < .01, "**", ifelse(p < .05, "*", ifelse(p < .10, "+", "")))
comparisons <- list(c("Low-Low", "Low-High"), c("Low-High", "High-High"), c("Low-Low", "High-High"))
plots <- means <- differences <- list()

for (measure in c("ccei", "ceiv")) {
  variable <- if (measure == "ccei") "ccei_g" else "ceiv_adjusted"
  label <- if (measure == "ccei") "Collective CCEI" else "Placebo-adjusted CEIV"
  mean_label <- if (measure == "ccei") "Mean Collective CCEI" else "Mean placebo-adjusted CEIV"
  result <- category_mean_summary(d, variable, "pair_category", "Low-High")
  stats <- rename(result$stats, pair_category = category)
  contrasts <- bind_rows(lapply(comparisons, function(categories) {
    contrast <- result$category_X[categories[2], ] - result$category_X[categories[1], ]
    estimate <- sum(contrast * coef(result$fit))
    se <- sqrt(drop(t(contrast) %*% vcov(result$fit) %*% contrast))
    p <- 2 * pt(-abs(estimate/se), 63)
    ks <- suppressWarnings(ks.test(d[[variable]][d$pair_category == categories[1]],
      d[[variable]][d$pair_category == categories[2]], exact = FALSE))
    data.frame(lower = categories[1], upper = categories[2], difference = estimate,
      se = se, p = p, cdf_D = unname(ks$statistic), cdf_p = ks$p.value,
      label = sprintf("Diff. = %.3f%s", estimate, sig_mark(p)))
  }))
  means[[measure]] <- mutate(stats, measure = measure)
  differences[[measure]] <- mutate(contrasts, measure = measure)
  gap <- if (measure == "ccei") .025 else .010
  top <- max(stats$high)
  bracket <- top + gap * c(1, 1, 3)
  bar <- ggplot(stats, aes(pair_category, mean, fill = pair_category)) +
    geom_col(width = .62, colour = "black", linewidth = .3) +
    geom_errorbar(aes(ymin = low, ymax = high), width = .16, linewidth = .45) +
    scale_fill_manual(values = c("Low-Low" = "#D99A99", "Low-High" = "#D8C98C", "High-High" = "#80ADD0")) +
    scale_x_discrete(labels = c("Low-Low" = "Low\nLow", "Low-High" = "Low\nHigh", "High-High" = "High\nHigh")) +
    labs(x = NULL, y = mean_label) + paper_theme +
    theme(legend.position = "none", plot.margin = margin(12, 12, 12, 12))
  if (measure == "ccei") {
    bar <- bar + scale_y_continuous(breaks = seq(.85, 1, .05), expand = c(0, 0)) +
      coord_cartesian(ylim = c(.84, 1.08))
  } else {
    bar <- bar + geom_hline(yintercept = 0, colour = "grey50", linewidth = .35) +
      scale_y_continuous(labels = scales::label_number(accuracy = .01), expand = c(0, 0)) +
      coord_cartesian(ylim = c(min(-.02, min(stats$low) - gap), max(bracket) + 1.5*gap))
  }
  for (i in seq_along(comparisons)) {
    x1 <- c(1, 2, 1)[i]; x2 <- c(2, 3, 3)[i]; y <- bracket[i]
    bar <- bar + annotate("segment", x = x1, xend = x2, y = y, yend = y) +
      annotate("segment", x = x1, xend = x1, y = y, yend = y - .7*gap) +
      annotate("segment", x = x2, xend = x2, y = y, yend = y - .7*gap) +
      annotate("label", x = mean(c(x1, x2)), y = y + .48*gap,
               label = contrasts$label[i], size = 3.8, fill = "white")
  }
  xlim <- if (measure == "ccei") c(0, 1.2) else {
    limits <- range(d$ceiv_adjusted)
    c(floor(limits[1]/.05)*.05, ceiling(limits[2]/.05)*.05)
  }
  ks_labels <- sprintf("%s vs %s:\nD = %.3f, %s", contrasts$lower[1:2], contrasts$upper[1:2],
    contrasts$cdf_D[1:2], ifelse(contrasts$cdf_p[1:2] < .001, "p < 0.001",
      sprintf("p = %.3f", contrasts$cdf_p[1:2])))
  cdf <- ggplot(d, aes(.data[[variable]], colour = pair_category, linetype = pair_category)) +
    stat_ecdf(geom = "step", linewidth = .9, pad = FALSE) +
    annotate("text", x = xlim[1] + .03*diff(xlim), y = .43, hjust = 0, vjust = 1,
      size = 3.5, label = paste(c("KS tests", ks_labels), collapse = "\n")) +
    scale_colour_manual(values = c("Low-Low" = "red", "Low-High" = "grey45", "High-High" = "blue")) +
    scale_linetype_manual(values = c("Low-Low" = "dashed", "Low-High" = "dotdash", "High-High" = "solid")) +
    scale_x_continuous(breaks = if (measure == "ccei") c(seq(0, 1, .25), 1.2) else c(-.6, -.4, -.2, 0, .2, .4),
      labels = if (measure == "ceiv") scales::label_number(accuracy = .1) else waiver(), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, .25), expand = c(0, 0)) +
    coord_cartesian(xlim = xlim) + labs(x = label, y = "Cumulative probability", colour = NULL, linetype = NULL) +
    paper_theme + theme(legend.position = "inside", legend.position.inside = c(.02, .98),
      legend.justification = c("left", "top"), legend.background = element_rect(fill = "white", colour = "black"),
      plot.margin = margin(12, 18, 12, 12))
  if (measure == "ceiv") cdf <- cdf + geom_vline(xintercept = 0, colour = "grey60", linewidth = .35)
  plots[[paste0(measure, "_bar")]] <- bar
  plots[[paste0(measure, "_cdf")]] <- cdf
  for (kind in c("bar", "cdf")) ggsave(file.path(panels, paste0("figure6_", measure, "_", kind, ".pdf")),
    plots[[paste0(measure, "_", kind)]], width = 5, height = 4.5)
}
write.csv(bind_rows(means), file.path(out, "figure6_category_means.csv"), row.names = FALSE)
write.csv(bind_rows(differences), file.path(out, "figure6_category_differences.csv"), row.names = FALSE)

# Estimate the existing four-outcome LPMs, then add the same mean benchmark.
group_controls <- c("mathscore_max", "mathscore_dist", "height_max", "height_dist", "male_diff",
  "outgoing_max", "outgoing_dist", "opened_max", "opened_dist", "agreeable_max", "agreeable_dist",
  "conscientious_max", "conscientious_dist", "stable_max", "stable_dist", "mathscore_diff_missing",
  "outgoing_diff_missing", "opened_diff_missing", "agreeable_diff_missing", "conscientious_diff_missing", "stable_diff_missing")
friend_controls <- c("inclass_n_friends_max", "inclass_n_friends_dist", "inclass_popularity_max", "inclass_popularity_dist", "friend")
share_controls <- c("corner_share_max", "corner_share_dist", "mid_share_max", "mid_share_dist")
full_controls <- c(group_controls, friend_controls, share_controls)
member_sd <- c(maximum = sd(d$ccei_max), minimum = sd(d$ccei_min))
stopifnot(!anyNA(d[c("ccei_max_01", "ccei_min_01", full_controls, "ceiv_placebo_mean")]))
estimate_models <- function(add_benchmark) {
  result <- list()
  for (specification in c("class_fe", "full_controls", "pair_fe")) {
    controls <- if (specification == "class_fe") character() else full_controls
    rhs <- c("ccei_max_01", "ccei_min_01", controls, if (add_benchmark) "ceiv_placebo_mean")
    fe <- if (specification == "pair_fe") "pair_fe" else "class_fe"
    for (outcome in 1:4) {
      d$outcome_indicator <- as.integer(d$joint_category == outcome)
      fit <- fixest::feols(as.formula(paste("outcome_indicator ~", paste(rhs, collapse = " + "), "|", fe)),
        data = d, vcov = ~class_fe, fixef.rm = "none", nthreads = 1, notes = FALSE,
        ssc = fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, t.df = "min"))
      stopifnot(nobs(fit) == 1304L)
      for (member in c("maximum", "minimum")) {
        variable <- if (member == "maximum") "ccei_max_01" else "ccei_min_01"
        estimate <- unname(coef(fit)[variable]); se <- unname(fixest::se(fit)[variable])
        stopifnot(is.finite(estimate), is.finite(se))
        result[[length(result) + 1L]] <- data.frame(specification = specification, outcome = outcome,
          member = member, estimate = estimate, se = se, low = estimate - qt(.975, 63)*se,
          high = estimate + qt(.975, 63)*se, p = 2*pt(-abs(estimate/se), 63),
          share = mean(d$joint_category == outcome), n = 1304L, pairs = 652L, clusters = 64L,
          benchmark_estimate = if (add_benchmark) unname(coef(fit)["ceiv_placebo_mean"]) else NA_real_)
      }
    }
  }
  x <- bind_rows(result)
  stopifnot(all(abs(tapply(x$estimate, interaction(x$specification, x$member), sum)) < 1e-8))
  scale <- unname(member_sd[x$member])/.1*100
  x$effect_pp <- x$estimate*scale; x$low_pp <- x$low*scale; x$high_pp <- x$high*scale
  x
}
baseline <- estimate_models(FALSE)
adjusted <- estimate_models(TRUE)
stored <- read.csv(file.path(code_dir, "results/collective_quality/joint_outcome_linear_ame.csv"))
comparison <- merge(baseline, stored, by = c("specification", "outcome", "member"), suffixes = c("", "_stored"))
stopifnot(nrow(comparison) == 24L, max(abs(comparison$estimate - comparison$estimate_stored)) < 1e-10,
  max(abs(comparison$se - comparison$se_stored)) < 1e-8,
  max(abs(comparison$low - comparison$low_stored)) < 1e-8,
  max(abs(comparison$high - comparison$high_stored)) < 1e-8)
write.csv(baseline, file.path(out, "figure7_baseline_ame.csv"), row.names = FALSE)
write.csv(adjusted, file.path(out, "figure7_ceiv_placebo_ame.csv"), row.names = FALSE)
ame <- plot_cei_ame(file.path(out, "figure7_ceiv_placebo_ame.csv"), panels,
  classification = "a", portrait = TRUE, prefix = "figure7_ceiv_placebo", member_sd = member_sd,
  return_plots = TRUE)

panel_title <- function(plot, label) plot + labs(title = label) +
  theme(plot.title = element_text(size = 12, margin = margin(b = 10)))
assemble <- function(body, title, note) plot_grid(
  ggdraw() + draw_label(title, x = .015, hjust = 0, size = 16), body,
  ggdraw() + draw_label(note, x = .015, y = .95, hjust = 0, vjust = 1, size = 9, lineheight = 1.15),
  ncol = 1, rel_heights = c(.055, 1, .10))
figure6 <- assemble(plot_grid(
  panel_title(plots$ccei_bar, "(a) Mean collective CCEI"),
  panel_title(plots$ccei_cdf, "(b) CDFs of collective CCEI"),
  panel_title(plots$ceiv_bar, "(c) Mean placebo-adjusted CEIV"),
  panel_title(plots$ceiv_cdf, "(d) CDFs of placebo-adjusted CEIV"), ncol = 2, align = "hv"),
  "Figure 6. Collective outcomes by members' individual CCEI category",
  paste("N = 1,304 pair-waves; Low-Low: 348, Low-High: 608, High-High: 348. CEIV adjustment subtracts the mean over 651 same-wave donors.",
    "Bars: normal 95% mean intervals. Differences: class-clustered t(63); + p < 0.10, * p < 0.05, ** p < 0.01. CDFs: ordinary KS tests.", sep = "\n"))
figure7 <- assemble(plot_grid(
  panel_title(ame$plots$maximum, "(a) Higher individual CCEI"),
  panel_title(ame$plots$minimum, "(b) Lower individual CCEI"), ncol = 2, align = "h"),
  "Figure 7. Individual rationality and joint collective outcomes",
  paste("Mean placebo CEIV is included in all three specifications. Other controls and joint-outcome definitions follow the existing figure.",
    "N = 1,304 pair-waves in 64 classes; 95% class-clustered t(63) intervals. One-SD increases: 0.0582 (higher CCEI), 0.1513 (lower CCEI).", sep = "\n"))
for (number in 6:7) {
  plot <- if (number == 6) figure6 else figure7
  for (extension in c("pdf", "png")) ggsave(file.path(out, paste0("figure", number, "_ceiv_placebo_review.", extension)),
    plot, width = if (number == 6) 10.5 else 12, height = if (number == 6) 10 else 5.1,
    dpi = 200, bg = "white")
}
writeLines(c("Review outputs only: no draft files or canonical figure assets are written.",
  "Figure 6: existing reported CEIV minus full-precision ceiv_placebo_mean; CCEI panels unchanged.",
  "Figure 7: ceiv_placebo_mean added to all three existing LPM specifications; original solver endpoint flags retained.",
  sprintf("Baseline replication: max coefficient error %.3g; max SE error %.3g.",
    max(abs(comparison$estimate - comparison$estimate_stored)), max(abs(comparison$se - comparison$se_stored)))),
  file.path(out, "validation.txt"))
cat("Review outputs:", out, "\n")
print(bind_rows(means))
print(adjusted[adjusted$outcome %in% c(2, 4), c("specification", "outcome", "member", "effect_pp", "low_pp", "high_pp", "p")])

# Table A7: retain Panel A; add the mean benchmark to all three Panel B models.
estimate_categories <- function(outcome, add_benchmark = FALSE) {
  results <- list()
  for (column in 1:3) {
    controls <- if (column == 1L) character() else full_controls
    rhs <- c("low_low", "high_high", controls, if (add_benchmark) "ceiv_placebo_mean")
    fe <- if (column == 3L) "pair_fe" else "class_fe"
    fit <- fixest::feols(as.formula(paste(paste0(outcome, "_g"), "~",
        paste(rhs, collapse = " + "), "|", fe)), data = d, vcov = ~class_fe,
      fixef.rm = "none", nthreads = 1, notes = FALSE,
      ssc = fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, t.df = "min"))
    terms <- c("low_low", "high_high", if (add_benchmark) "ceiv_placebo_mean")
    stopifnot(nobs(fit) == 1304L, all(terms %in% names(coef(fit))))
    results[[column]] <- data.frame(outcome = outcome, benchmark = add_benchmark,
      column = column, term = terms, estimate = unname(coef(fit)[terms]),
      se = unname(fixest::se(fit)[terms]),
      p = 2*pt(-abs(coef(fit)[terms]/fixest::se(fit)[terms]), 63),
      r2 = unname(fixest::r2(fit, "r2")), n = 1304L, clusters = 64L)
  }
  bind_rows(results)
}
stopifnot(all(d$low_low == (d$pair_category == "Low-Low")),
          all(d$high_high == (d$pair_category == "High-High")))
a7_a <- estimate_categories("ccei")
a7_b_original <- estimate_categories("ceiv")
a7_b <- estimate_categories("ceiv", TRUE)
write.csv(bind_rows(a7_a, a7_b_original, a7_b),
          file.path(out, "table_A7_coefficients.csv"), row.names = FALSE)

latex_row <- function(label, cells) paste0(label, " & ", paste(cells, collapse = " & "), " \\\\")
table_lines <- c("\\begin{tabular}{lccc}\\toprule",
  "& \\multicolumn{3}{c}{Individual CCEI category dummies}\\\\",
  "\\cmidrule(lr){2-4}", "& (1) & (2) & (3)\\\\\\midrule")
for (panel in c("A", "B")) {
  x <- if (panel == "A") a7_a else a7_b
  title <- if (panel == "A") "Group CCEI" else "Group CEIV"
  table_lines <- c(table_lines, paste0("\\multicolumn{4}{l}{\\textit{Panel ", panel, ": ", title, "}}\\\\[3pt]"))
  labels <- c(low_low = "Low--Low pair", high_high = "High--High pair",
              ceiv_placebo_mean = "Mean placebo CEIV")
  for (term in unique(x$term)) {
    rows <- x[x$term == term, ]; rows <- rows[order(rows$column), ]
    table_lines <- c(table_lines,
      latex_row(labels[[term]], paste0(sprintf("%.3f", rows$estimate),
        "\\textsuperscript{", sig_mark(rows$p), "}")),
      latex_row("", sprintf("(%.3f)", rows$se)))
  }
  diagnostics <- x[x$term == "low_low", ]; diagnostics <- diagnostics[order(diagnostics$column), ]
  table_lines <- c(table_lines, latex_row("Observations", rep("1,304", 3)),
    latex_row("R-squared", sprintf("%.3f", diagnostics$r2)), "\\midrule")
}
table_lines <- c(table_lines, latex_row("Fixed effects", c("Class", "Class", "Pair")),
  latex_row("Student and friendship controls", c("", "$\\checkmark$", "$\\checkmark$")),
  latex_row("Corner/midpoint share controls", c("", "$\\checkmark$", "$\\checkmark$")),
  "\\bottomrule\\end{tabular}")
fragment <- file.path(out, "table_A7_ceiv_placebo_fragment.tex")
writeLines(table_lines, fragment)

# Confirm that the original Panel A and unadjusted Panel B reproduce A7.
original_table <- readLines(file.path(code_dir, "results/tables/collective_ccei_ceiv_categories.tex"))
numbers <- function(line) as.numeric(regmatches(line, gregexpr("-?[0-9]+\\.[0-9]{3}", line))[[1]])
for (panel in c("A", "B")) {
  x <- if (panel == "A") a7_a else a7_b_original
  start <- grep(paste0("Panel ", panel, ":"), original_table, fixed = TRUE)
  block <- original_table[start:(start + 7L)]
  for (term in c("low_low", "high_high")) {
    label <- if (term == "low_low") "Low--Low pair" else "High--High pair"
    index <- grep(label, block, fixed = TRUE)
    rows <- x[x$term == term, ]; rows <- rows[order(rows$column), ]
    stopifnot(max(abs(rows$estimate - numbers(block[index]))) < .00050001,
              max(abs(rows$se - numbers(block[index + 1L]))) < .00050001)
  }
  index <- grep("R-squared", block, fixed = TRUE)
  stopifnot(max(abs(x$r2[x$term == "low_low"] - numbers(block[index]))) < .00050001)
}
document <- c("\\documentclass[11pt]{article}", "\\usepackage[margin=0.8in]{geometry}",
  "\\usepackage[T1]{fontenc}", "\\usepackage{lmodern,booktabs,amssymb}",
  "\\pagestyle{empty}", "\\begin{document}", "\\begin{center}",
  "{\\large Table A7. Collective Outcomes with a CEIV Placebo Control}\\par\\vspace{1em}",
  "\\input{table_A7_ceiv_placebo_fragment.tex}", "\\end{center}", "\\vspace{0.5em}",
  "\\noindent\\footnotesize\\textit{Notes:} Review version. Panel A is unchanged. Panel B includes mean placebo CEIV in all three specifications; its dependent variable is the original group CEIV. Low--High pairs are the omitted category. Each benchmark averages 651 non-own donors in the same wave. All models use 1,304 pair-waves from 652 pairs in 64 classes. Standard errors in parentheses are clustered by class; inference uses $t(63)$. Columns (2)--(3) retain the existing student, friendship, missing-value and corner/midpoint share controls. $+$, $*$ and $**$ denote $p<0.10$, $p<0.05$ and $p<0.01$, respectively.",
  "\\end{document}")
writeLines(document, file.path(out, "table_A7_ceiv_placebo_review.tex"))
writeLines(c("Baseline Panel A and original Panel B reproduce the canonical Table A7 at displayed precision.",
  "Review Panel B adds ceiv_placebo_mean to all three specifications; Panel A is unchanged.",
  "No draft files or canonical table fragments are written."),
  file.path(out, "table_A7_validation.txt"))
print(a7_b)
