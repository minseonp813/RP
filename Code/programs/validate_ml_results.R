#!/usr/bin/env Rscript
# Independently check saved split results and their published aggregates.
suppressPackageStartupMessages({library(haven); library(jsonlite)})
script <- sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value = TRUE))
code_dir <- dirname(dirname(normalizePath(script)))
output_root <- Sys.getenv('ML_OUTPUT_ROOT', if (Sys.getenv('ML_SMOKE', '0') == '1') 'results/ML_smoke' else 'results')
if (!grepl('^/', output_root)) output_root <- file.path(code_dir, output_root)
model_dir <- file.path(output_root, 'ML')
table_dir <- file.path(output_root, 'tables/ML')
meta <- fromJSON(file.path(model_dir, 'run_metadata.json'))
stopifnot(isTRUE(meta$completed))
plot_only <- '--plot-only' %in% commandArgs(TRUE)
check_plots <- plot_only || file.exists(file.path(output_root, 'figures/ML/figure9_plot_data.csv'))
checks <- list()
record <- function(name, passed, detail = '') {
  checks[[length(checks) + 1L]] <<- data.frame(check = name, passed = isTRUE(passed), detail = as.character(detail))
}
near <- function(x, y, tolerance = 1e-10) length(x) == length(y) && all(is.finite(x)) && all(is.finite(y)) && max(c(0, abs(x - y))) < tolerance
read_table <- function(name) read.csv(file.path(table_dir, paste0(name, '.csv')), stringsAsFactors = FALSE)
sample <- read.csv(file.path(model_dir, 'analysis_sample.csv'), stringsAsFactors = FALSE)
raw <- as.data.frame(read_dta(file.path(code_dir, 'data/panel_individual.dta')))
clan_output <- read_table('clan_estimates')
methods <- c('glmnet', 'gbm', 'pcaNNet', 'rf')
row_key <- function(x, columns) do.call(paste, c(x[columns], sep = '\r'))
compare_columns <- function(actual, expected, keys, columns, check) {
  a <- row_key(actual, keys); e <- row_key(expected, keys)
  good <- !anyDuplicated(a) && !anyDuplicated(e) && setequal(a, e)
  if (good) {
    actual <- actual[match(e, a), , drop = FALSE]
    good <- all(vapply(columns, function(column) near(actual[[column]], expected[[column]]), logical(1)))
  }
  record(check, good, paste(nrow(expected), 'expected rows'))
}

if (!plot_only) {
  record('run_has_four_learners', setequal(meta$methods, methods))
  record('production_has_250_splits', isTRUE(meta$pilot) || meta$splits == 250L)
  record('sample_is_2560_rows_64_classes', nrow(sample) == 2560L && length(unique(sample$class)) == 64L && meta$observations == 2560L && meta$classes == 64L)
  record('sample_row_ids_unique_and_match_defined_distance', !anyDuplicated(sample$row_id) && setequal(sample$row_id, which(!is.na(raw$Ihat_ig))))
  record('canonical_input_matches_recorded_hash', identical(unname(tools::md5sum(file.path(code_dir, 'data/panel_individual.dta'))), meta$input_md5))
  record('benchmark_and_choice_controls_present', all(c('M_ccei', 'corner_share_i', 'corner_share_diff', 'mid_share_i', 'mid_share_diff') %in% meta$controls))
  record('CCEI_treatment_defining_predictors_excluded', !any(c('ccei_i', 'ccei_j', 'ccei_diff', 'ccei_gap_ij') %in% meta$controls))
  record('outcome_and_benchmark_are_current', identical(meta$outcome, 'Ihat_ig') && identical(meta$benchmark, 'M_ccei'))
  paths <- list.files(meta$checkpoint_directory, pattern = '\\.rds$', full.names = TRUE)
  results <- lapply(paths, readRDS)
  record('complete_current_signature_checkpoints', length(results) == meta$splits * 4L && all(vapply(results, function(z) isTRUE(z$complete) && identical(z$signature, meta$signature), logical(1))))
  ids <- vapply(results, function(z) paste(z$split, z$learner), character(1))
  expected_ids <- as.vector(outer(seq_len(meta$splits), methods, paste))
  record('each_split_learner_present_once', !anyDuplicated(ids) && setequal(ids, expected_ids))
  same_outer <- list()
  for (z in results) {
    id <- paste(z$split, z$learner, sep = '/')
    outer <- z$outer_audit
    train_classes <- as.character(outer$class[outer$role == 'training'])
    holdout_classes <- as.character(outer$class[outer$role == 'holdout'])
    record('outer_classes_disjoint', !length(intersect(train_classes, holdout_classes)) && length(train_classes) == 42L && length(holdout_classes) == 22L && setequal(c(train_classes, holdout_classes), as.character(sample$class)), id)
    scores <- z$scores
    test_sample <- sample[as.character(sample$class) %in% holdout_classes, ]
    record('scores_are_exactly_outer_holdout_rows', !anyDuplicated(scores$row_id) && setequal(scores$row_id, test_sample$row_id) && all(is.finite(scores$S)), id)
    assigned <- paste(sort(train_classes), collapse = ',')
    previous <- same_outer[[as.character(z$split)]]
    record('outer_assignment_same_across_learners', is.null(previous) || identical(previous, assigned), id)
    same_outer[[as.character(z$split)]] <- assigned
    audit <- z$inner_audit
    stages <- if (z$learner == 'rf') 'correction' else c('treated', 'control', 'correction')
    record('inner_CV_has_four_folds_per_tuned_stage', setequal(audit$stage, stages) && nrow(audit) == 4L * length(stages) && all(table(audit$stage) == 4L), id)
    overlap_ok <- TRUE
    for (j in seq_len(nrow(audit))) {
      train <- strsplit(as.character(audit$training_classes[j]), ',', fixed = TRUE)[[1]]
      valid <- strsplit(as.character(audit$validation_classes[j]), ',', fixed = TRUE)[[1]]
      overlap_ok <- overlap_ok && !length(intersect(train, valid)) && !length(intersect(c(train, valid), holdout_classes)) && all(c(train, valid) %in% train_classes) && audit$class_overlap[j] == 0L && audit$training_rows[j] > 0L && audit$validation_rows[j] > 0L
    }
    record('inner_CV_class_groups_disjoint', overlap_ok, id)
    terms <- z$regression_terms
    record('M_retained_in_GATES_and_BLP', all(c('GATES', 'BLP') %in% terms$stage) && all(vapply(c('GATES', 'BLP'), function(stage) 'M_ccei' %in% terms$term[terms$stage == stage], logical(1))), id)
    stats <- rbind(z$gates[c('estimate', 'low', 'high', 'p_left', 'p_right')], z$blp[c('estimate', 'low', 'high', 'p_left', 'p_right')], z$extreme, z$clan[c('estimate', 'low', 'high', 'p_left', 'p_right')])
    record('split_statistics_finite_and_ordered', all(is.finite(as.matrix(stats))) && all(stats$low <= stats$estimate & stats$estimate <= stats$high) && all(stats$p_left >= 0 & stats$p_left <= 1 & stats$p_right >= 0 & stats$p_right <= 1) && near(stats$p_left + stats$p_right, rep(1, nrow(stats))), id)
    record('five_GATES_quintiles_present', nrow(z$gates) == 5L && identical(sort(z$gates$quintile), 1:5), id)
    record('GATES_extreme_difference_matches', near(z$extreme$estimate, z$gates$estimate[z$gates$quintile == 5] - z$gates$estimate[z$gates$quintile == 1]), id)
    clan_split_ok <- TRUE
    means_ok <- TRUE
    for (trait in meta$clan_variables) {
      rows <- z$clan[z$clan$variable == trait, ]
      less <- rows$estimate[rows$group == 'less']; more <- rows$estimate[rows$group == 'more']; difference <- rows$estimate[rows$group == 'difference']
      clan_split_ok <- clan_split_ok && nrow(rows) == 3L && near(difference, less - more)
      trait_values <- if (trait %in% names(raw)) raw[[trait]] else if (trait == 'malepair_01') as.numeric(raw$male_i == 0 & raw$male_j == 1) else if (trait == 'malepair_10') as.numeric(raw$male_i == 1 & raw$male_j == 0) else if (trait == 'malepair_11') as.numeric(raw$male_i == 1 & raw$male_j == 1) else if (trait == 'friendship_mutual') as.numeric(raw$friendship == 2) else as.numeric(raw$friendship == 1)
      means_ok <- means_ok && near(less, mean(trait_values[scores$row_id[scores$quintile == 5]])) && near(more, mean(trait_values[scores$row_id[scores$quintile == 1]]))
    }
    record('split_CLAN_differences_match_group_means', clan_split_ok && means_ok, id)
  }
  combine <- function(slot) do.call(rbind, lapply(results, function(z) cbind(outcome = meta$outcome, learner = z$learner, split = z$split, z[[slot]])))
  recompute <- function(x, keys) {
    groups <- split(x, row_key(x, keys))
    do.call(rbind, lapply(groups, function(z) {
      statistics <- vapply(z[c('estimate', 'low', 'high', 'p_left', 'p_right')], median, numeric(1))
      cbind(z[1, keys, drop = FALSE], as.data.frame(as.list(statistics[c('estimate', 'low', 'high')])), splits = nrow(z), p_adjusted = min(1, 4 * min(statistics[c('p_left', 'p_right')])))
    }))
  }
  for (name in c('gates', 'blp', 'extreme')) {
    keys <- c('outcome', 'learner', if (name == 'gates') 'quintile' else if (name == 'blp') 'term')
    expected <- recompute(combine(name), keys)
    actual <- read_table(switch(name, gates = 'gates_estimates', blp = 'blp_estimates', extreme = 'gates_extreme_difference'))
    compare_columns(actual, expected, keys, c('estimate', 'low', 'high', 'splits', 'p_adjusted'), paste0(name, '_median_CI_and_p_adjustment_recomputed'))
  }
  clan <- recompute(combine('clan'), c('outcome', 'learner', 'variable', 'group'))
  record('CLAN_has_exactly_one_row_per_learner_trait', nrow(clan_output) == 4L * length(meta$clan_variables) && !anyDuplicated(row_key(clan_output, c('outcome', 'learner', 'variable'))))
  for (group in c('less', 'more', 'difference')) {
    z <- clan[clan$group == group, ]
    column_names <- if (group == 'difference') c(estimate = 'difference', low = 'low', high = 'high', p_adjusted = 'p_adjusted') else setNames(paste0(if (group == 'less') 'less_aligned_' else 'more_aligned_', c('mean', 'low', 'high')), c('estimate', 'low', 'high'))
    actual <- clan_output[c('outcome', 'learner', 'variable', unname(column_names))]
    names(actual)[match(unname(column_names), names(actual))] <- names(column_names)
    compare_columns(actual, z, c('outcome', 'learner', 'variable'), names(column_names), paste0('CLAN_', group, '_medians_recomputed'))
  }
  criteria <- do.call(rbind, lapply(results, function(z) data.frame(learner = z$learner, gates_score = z$criteria[['gates_score']], blp_score = z$criteria[['blp_score']])))
  expected <- aggregate(criteria[c('gates_score', 'blp_score')], criteria['learner'], median)
  compare_columns(read_table('learner_criteria'), expected, 'learner', c('gates_score', 'blp_score'), 'learner_selection_criteria_recomputed')
  score_rows <- combine('scores')
  score_groups <- split(score_rows, row_key(score_rows, c('learner', 'row_id')))
  expected_scores <- do.call(rbind, lapply(score_groups, function(z) data.frame(learner = z$learner[1], row_id = z$row_id[1], het_score = mean(z$S), held_out_splits = nrow(z))))
  actual_scores <- read.csv(file.path(model_dir, 'oos_scores.csv'))
  compare_columns(actual_scores, expected_scores, c('learner', 'row_id'), c('het_score', 'held_out_splits'), 'out_of_sample_score_averages_recomputed')
  record('full_run_covers_every_person_wave_out_of_sample', isTRUE(meta$pilot) || nrow(actual_scores) == nrow(sample) * 4L)
}

if (plot_only) {
  previous <- fromJSON(file.path(model_dir, 'validation.json'))
  stopifnot(identical(previous$signature, meta$signature), isTRUE(previous$all_passed))
  saved_checks <- read.csv(file.path(model_dir, 'checks.csv'), stringsAsFactors = FALSE)
  saved_checks <- saved_checks[!grepl('^figure9_', saved_checks$check), ]
}
if (check_plots) {
  plot <- read.csv(file.path(output_root, 'figures/ML/figure9_plot_data.csv'))
  selected <- c('mathscore_i', 'height_i', 'malepair_01', 'malepair_11', 'outgoing_i', 'inclass_popularity_i', 'inclass_popularity_diff', 'inclass_n_friends_i', 'inclass_n_diff', 'friendship_mutual', 'post', 'pblclass_horizontal_i', 'teacher_induce_i', 'peer_reciprocal_i', 'class_outcast_i')
  record('figure9_has_exactly_fifteen_boosting_rows', nrow(plot) == 15L && !anyDuplicated(plot$variable) && setequal(plot$variable, selected) && all(plot$learner == 'gbm') && all(plot$outcome == 'Ihat_ig'))
  raw$malepair_01 <- as.numeric(raw$male_i == 0 & raw$male_j == 1)
  raw$malepair_11 <- as.numeric(raw$male_i == 1 & raw$male_j == 1)
  raw$friendship_mutual <- as.numeric(raw$friendship == 2)
  sd_expected <- vapply(plot$variable, function(variable) sd(raw[[variable]][sample$row_id]), numeric(1))
  clan <- clan_output[clan_output$learner == 'gbm', ]
  clan <- clan[match(plot$variable, clan$variable), ]
  record('figure9_SD_uses_exact_ML_analysis_sample', near(plot$sample_sd, sd_expected) && all(plot$sample_n == 2560L))
  record('figure9_preserves_less_minus_more_alignment_sign', near(plot$estimate, clan$difference / sd_expected) && near(plot$conf_low, clan$low / sd_expected) && near(plot$conf_high, clan$high / sd_expected))
  record('figure9_significance_uses_adjusted_p', near(plot$p_adjusted, clan$p_adjusted) && all(plot$significant == (clan$p_adjusted < .05)))
  output_names <- c(paste0('Figure_clan_selected_boosting_', c('demographics', 'network', 'classroom'), '.pdf'), 'Figure9_boosting_preview.png')
  record('figure9_panels_and_preview_exist', all(file.exists(file.path(output_root, 'figures/ML', output_names))))
}

checks <- do.call(rbind, checks)
if (plot_only) checks <- rbind(saved_checks, checks)
write.csv(checks, file.path(model_dir, 'checks.csv'), row.names = FALSE)
summary <- list(signature = meta$signature, all_passed = all(checks$passed), checks = nrow(checks), failed = checks$check[!checks$passed], splits = meta$splits, observations = nrow(sample), pilot = meta$pilot, plots_checked = any(grepl('^figure9_', checks$check)), completed_utc = format(Sys.time(), tz = 'UTC', usetz = TRUE))
write_json(summary, file.path(model_dir, 'validation.json'), pretty = TRUE, auto_unbox = TRUE)
if (!all(checks$passed)) stop(sum(!checks$passed), ' ML validation checks failed; see ML/checks.csv.')
cat(nrow(checks), 'ML validation checks passed.\n')
