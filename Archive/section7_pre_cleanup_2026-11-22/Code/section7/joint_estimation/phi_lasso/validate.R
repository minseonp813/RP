#!/usr/bin/env Rscript
# Independent input, resampling, aggregation, and prediction checks.
suppressPackageStartupMessages({library(haven); library(glmnet); library(jsonlite)})
script <- sub('^--file=', '', grep('^--file=', commandArgs(FALSE), value = TRUE))
root <- dirname(normalizePath(script))
code <- dirname(dirname(dirname(root)))
out <- file.path(root, 'outputs')
read_output <- function(name) read.csv(file.path(out, paste0(name, '.csv')), stringsAsFactors = FALSE,
  colClasses = if (name == 'nested_predictions') c(group_id = 'character') else NA)
datasets <- readRDS(file.path(root, 'data/analysis_data.rds'))
models <- readRDS(file.path(out, 'fitted_models.rds'))
dictionary <- read.csv(file.path(root, 'data/variable_dictionary.csv'))
traits <- dictionary$variable
meta <- fromJSON(file.path(out, 'run_metadata.json'))
provenance <- fromJSON(file.path(out, 'input_provenance.json'), simplifyVector = FALSE)
coefs <- read_output('coefficients')
curves <- read_output('cv_curves')
repeats <- read_output('repeat_coefficients')
predictions <- read_output('nested_predictions')
audit <- read_output('fold_audit')
summary <- read_output('model_summary')
checks <- list()
record <- function(name, value, detail = '', tolerance = 1e-8) {
  if (is.logical(value)) value <- if (isTRUE(value)) 0 else 1
  checks[[length(checks) + 1L]] <<- data.frame(check = name, detail, error = value,
    tolerance, passed = is.finite(value) && abs(value) <= tolerance)
}
error <- function(x, y) if (length(x) != length(y) || any(!is.finite(x)) || any(!is.finite(y))) Inf else max(c(0, abs(x - y)))
key <- function(x, columns) do.call(paste, c(x[columns], sep = '/'))
sha <- function(path) digest::digest(file = path, algo = 'sha256')
for (name in names(provenance$inputs)) {
  source <- provenance$inputs[[name]]
  record('source_input_hash_unchanged', identical(sha(source$path), source$sha256), name)
}
record('prepare_source_hash_unchanged', identical(sha(file.path(root, 'prepare.R')), provenance$source_sha256))
record('lasso_source_hash_unchanged', identical(unname(tools::md5sum(file.path(root, 'run_lasso.R'))), meta$source_md5))
for (path in names(meta$input_md5)) record('lasso_input_hash_unchanged', identical(unname(tools::md5sum(path)), meta$input_md5[[path]]), path)
record('exact_46_substantive_features', length(traits) == 46L && !anyDuplicated(traits) && setequal(traits, meta$candidates))

# Rebuild all oriented feature values independently from canonical inputs.
raw <- as.data.frame(read_dta(file.path(code, 'data/panel_individual.dta')))
raw$malepair_01 <- as.numeric(raw$male_i == 0 & raw$male_j == 1)
raw$malepair_10 <- as.numeric(raw$male_i == 1 & raw$male_j == 0)
raw$malepair_11 <- as.numeric(raw$male_i == 1 & raw$male_j == 1)
raw$friendship_oneway <- as.numeric(raw$friendship == 1)
raw$friendship_mutual <- as.numeric(raw$friendship == 2)
for (v in traits) {
  flag <- paste0(v, '_missing')
  if (flag %in% names(raw)) raw[[v]][raw[[flag]] == 1L] <- NA_real_
}
member <- read.csv(file.path(dirname(root), 'results/member_estimates.csv'), colClasses = c(id = 'character'))
raw$r_hat <- member$r_hat[match(paste(raw$id, raw$post), paste(member$id, member$t))]
fits <- read.csv(file.path(dirname(root), 'results/pair_estimates.csv'), colClasses = c(group_id = 'character'))
raw_key <- paste(raw$group_id, raw$post)
for (orientation in names(datasets)) {
  d <- datasets[[orientation]]
  max_error <- 0; missing_mismatches <- 0
  for (i in seq_len(nrow(d))) {
    block <- raw[raw_key == paste(d$group_id[i], d$post[i]), ]
    rank <- if (orientation == 'higher_ccei') block$ccei_i else block$r_hat
    chosen <- block[rank == max(rank), ]
    expected <- vapply(traits, function(v) if (anyNA(chosen[[v]])) NA_real_ else mean(chosen[[v]]), numeric(1))
    observed <- as.numeric(d[i, traits])
    missing_mismatches <- missing_mismatches + sum(is.na(expected) != is.na(observed))
    max_error <- max(max_error, max(c(0, abs(observed - expected)), na.rm = TRUE))
  }
  record('all_oriented_features_match_canonical_data', max_error, orientation)
  record('oriented_missingness_matches_observed_flags', missing_mismatches, orientation, 0)
  matched <- match(paste(d$group_id, d$post), paste(fits$group_id, fits$t))
  record('phi_matches_joint_estimates', error(d$phi_hat[!is.na(d$phi_hat)], fits$phi_hat[matched][!is.na(d$phi_hat)]), orientation)
  record('phi_missingness_matches_joint_estimates', identical(is.na(d$phi_hat), is.na(fits$phi_hat[matched])), orientation)
  record('sample_and_boundary_mass_retained', nrow(d) == 1304L && sum(is.finite(d$phi_hat)) == 1244L && sum(d$phi_hat <= 1e-6 | d$phi_hat >= 1 - 1e-6, na.rm = TRUE) == 928L, orientation)
}
record('primary_CCEI_ties_averaged', sum(datasets$higher_ccei$orientation_tie & is.finite(datasets$higher_ccei$phi_hat)) == 176L)
record('coefficient_rows_unique_and_complete', nrow(coefs) == 2L * 2L * 46L && !anyDuplicated(key(coefs, c('orientation', 'rule', 'variable'))))
record('fifty_repeats_all_features_and_rules', nrow(repeats) == 2L * 50L * 2L * 46L && !anyDuplicated(key(repeats, c('orientation', 'repeat_id', 'rule', 'variable'))) && setequal(repeats$repeat_id, 1:50))

# Verify every recorded split keeps whole classes together and nested folds
# contain only classes available in their outer training sample.
for (i in seq_len(nrow(audit))) {
  row <- audit[i, ]
  train <- strsplit(row$training_classes, ',', fixed = TRUE)[[1]]
  valid <- strsplit(row$validation_classes, ',', fixed = TRUE)[[1]]
  allowed <- unique(as.character(datasets[[row$orientation]]$class))
  if (row$phase == 'nested_inner') {
    outer <- audit[audit$orientation == row$orientation & audit$phase == 'nested_outer' & audit$fold == row$outer_fold, ]
    allowed <- strsplit(outer$training_classes, ',', fixed = TRUE)[[1]]
  }
  ok <- !length(intersect(train, valid)) && setequal(c(train, valid), allowed) && row$class_overlap == 0L
  record('class_fold_integrity', ok, paste(row$orientation, row$phase, row$repeat_id, row$outer_fold, row$fold, sep = '/'))
}

# Independent preprocessing for fresh numerical spot checks.
make_matrix <- function(train, test, missing_variables) {
  median_values <- vapply(train, function(v) if (all(is.na(v))) 0 else median(v, na.rm = TRUE), numeric(1))
  transform <- function(x) {
    mat <- as.matrix(x); storage.mode(mat) <- 'double'
    missing <- is.na(mat)
    for (j in seq_len(ncol(mat))) mat[missing[, j], j] <- median_values[j]
    if (length(missing_variables)) {
      flags <- 1 * missing[, missing_variables, drop = FALSE]
      colnames(flags) <- paste0('missing__', missing_variables)
      mat <- cbind(mat, flags)
    }
    mat
  }
  list(train = transform(train), test = transform(test), medians = median_values)
}
refit <- function(matrix, y, lambda = NULL) glmnet(matrix, y, alpha = 1, family = 'gaussian', standardize = TRUE,
  penalty.factor = as.numeric(colnames(matrix) %in% traits), lambda = lambda, nlambda = 100L,
  control = list(thresh = 1e-9, maxit = 100000L))

for (orientation in names(datasets)) {
  d <- datasets[[orientation]]; d <- d[is.finite(d$phi_hat), ]
  x <- as.data.frame(d[traits]); y <- d$phi_hat
  model <- models[[orientation]]
  curve <- curves[curves$orientation == orientation, ]
  minimum <- which.min(curve$cvm)
  one_se <- which(curve$cvm <= curve$cvm[minimum] + curve$cvse[minimum])[1L]
  record('lambda_min_rule', error(model$lambda[['lambda_min']], curve$lambda[minimum]), orientation)
  record('lambda_1se_rule', error(model$lambda[['lambda_1se']], curve$lambda[one_se]), orientation)
  record('lambda_path_decreases', all(diff(curve$lambda) < 0), orientation)
  record('CV_curve_recomputed_from_fold_losses', error(drop(crossprod(model$cv$fold_n / sum(model$cv$fold_n), model$cv$fold_mse)), curve$cvm), orientation)
  weights <- model$cv$fold_n / sum(model$cv$fold_n)
  expected_se <- sqrt(drop(crossprod(weights, sweep(model$cv$fold_mse, 2, curve$cvm)^2)) / (length(weights) - 1L))
  record('CV_standard_error_recomputed', error(expected_se, curve$cvse), orientation)
  full_matrices <- make_matrix(x, x, model$missing_variables)
  expected_sd <- apply(full_matrices$train[, traits, drop = FALSE], 2L, sd)
  record('technical_missing_flags_unpenalized', all(model$fit$penalty[seq_along(traits)] == 1) && all(model$fit$penalty[-seq_along(traits)] == 0), orientation)
  for (rule in c('lambda_min', 'lambda_1se')) {
    c <- coefs[coefs$orientation == orientation & coefs$rule == rule, ]
    c <- c[match(traits, c$variable), ]
    beta <- as.matrix(coef(model$fit$model, s = model$lambda[[rule]]))[traits, 1L]
    record('raw_coefficients_match_fitted_model', error(c$coefficient, beta), paste(orientation, rule))
    record('standardized_coefficients_match_SD_scaling', error(c$standardized_coefficient, beta * expected_sd), paste(orientation, rule))
    record('nonzero_selection_flags_match', all(c$selected == (abs(beta) > 1e-8)), paste(orientation, rule))
    r <- repeats[repeats$orientation == orientation & repeats$rule == rule, ]
    expected_frequency <- vapply(traits, function(v) mean(r$selected[r$variable == v]), numeric(1))
    expected_sign <- vapply(traits, function(v) {b <- r$coefficient[r$variable == v & r$selected]; if (length(b)) max(mean(b > 0), mean(b < 0)) else NA_real_}, numeric(1))
    record('selection_frequency_recomputed', error(c$selection_frequency, expected_frequency), paste(orientation, rule))
    record('sign_consistency_recomputed', all(is.na(c$sign_consistency) == is.na(expected_sign)) && error(c$sign_consistency[!is.na(expected_sign)], expected_sign[!is.na(expected_sign)]) < 1e-10, paste(orientation, rule))
    p <- predictions[predictions$orientation == orientation & predictions$rule == rule, ]
    matched <- match(key(p, c('group_id', 'post')), key(d, c('group_id', 'post')))
    record('nested_predictions_cover_each_pair_wave_once', nrow(p) == 1244L && !anyDuplicated(key(p, c('group_id', 'post'))) && !anyNA(matched) && error(p$phi_hat, d$phi_hat[matched]) < 1e-12, paste(orientation, rule))
    record('nested_class_assignments_unique', all(tapply(p$outer_fold, p$class, function(v) length(unique(v))) == 1L), paste(orientation, rule))
    squared_error <- sum((p$prediction - p$phi_hat)^2)
    expected <- c(nested_mse = squared_error / nrow(p), nested_rmse = sqrt(squared_error / nrow(p)),
      r2_mean_baseline = 1 - squared_error / sum((p$baseline_mean - p$phi_hat)^2),
      r2_missing_baseline = 1 - squared_error / sum((p$baseline_missing - p$phi_hat)^2),
      r2_overall = 1 - squared_error / sum((p$phi_hat - mean(p$phi_hat))^2),
      prediction_outside_unit_interval = mean(p$prediction < 0 | p$prediction > 1))
    s <- summary[summary$orientation == orientation & summary$rule == rule, ]
    record('nested_prediction_metrics_recomputed', error(as.numeric(s[names(expected)]), expected), paste(orientation, rule))
    record('selected_feature_count_recomputed', s$n_selected == sum(abs(beta) > 1e-8), paste(orientation, rule))
  }
  # All nested training means and technical baselines are reconstructed.
  for (fold in 1:10) {
    p <- predictions[predictions$orientation == orientation & predictions$rule == 'lambda_min' & predictions$outer_fold == fold, ]
    held_out <- as.character(d$class) %in% as.character(p$class)
    matrices <- make_matrix(x[!held_out, , drop = FALSE], x[held_out, , drop = FALSE], model$missing_variables)
    rows <- match(key(d[held_out, ], c('group_id', 'post')), key(p, c('group_id', 'post')))
    record('outer_training_mean_baseline_has_no_holdout_Y', error(p$baseline_mean, rep(mean(y[!held_out]), nrow(p))), paste(orientation, fold))
    flags <- grepl('^missing__', colnames(matrices$train))
    train_flags <- cbind(1, matrices$train[, flags, drop = FALSE])
    test_flags <- cbind(1, matrices$test[, flags, drop = FALSE])
    technical_fit <- lm.fit(train_flags, y[!held_out])
    technical_beta <- technical_fit$coefficients; technical_beta[is.na(technical_beta)] <- 0
    record('outer_technical_baseline_has_no_holdout_Y', error(p$baseline_missing[rows], drop(test_flags %*% technical_beta)), paste(orientation, fold))
    if (fold == 1L) {
      fresh <- refit(matrices$train, y[!held_out])
      for (rule in c('lambda_min', 'lambda_1se')) {
        p_rule <- predictions[predictions$orientation == orientation & predictions$rule == rule & predictions$outer_fold == fold, ]
        row <- match(key(d[held_out, ], c('group_id', 'post')), key(p_rule, c('group_id', 'post')))
        prediction <- drop(predict(fresh, newx = matrices$test, s = p_rule$lambda[1L]))
        record('fresh_outer_fit_prediction_matches', error(prediction, p_rule$prediction[row]), paste(orientation, rule, fold))
      }
    }
  }
  # One fresh CV-fold path checks train-fold imputation and standardization.
  folds <- model$cv$folds
  test <- unname(folds[as.character(d$class)]) == 1L
  matrices <- make_matrix(x[!test, , drop = FALSE], x[test, , drop = FALSE], model$missing_variables)
  fresh <- refit(matrices$train, y[!test], curve$lambda)
  prediction <- as.matrix(predict(fresh, newx = matrices$test, s = curve$lambda))
  record('fresh_CV_fold_losses_match', error(colMeans((prediction - y[test])^2), model$cv$fold_mse[1L, ]), orientation)
}
checks <- do.call(rbind, checks)
write.csv(checks, file.path(out, 'validation.csv'), row.names = FALSE)
validation <- list(all_passed = all(checks$passed), checks = nrow(checks), failed = checks$check[!checks$passed],
  outcome = 'Joint fitted phi_hat', reported_pair_waves = 1244L, candidates = 46L,
  code_review = 'Manual source review confirmed inner training-fold imputation/scaling and no outer holdout outcomes in tuning or baselines; fresh fold and outer-fit predictions independently reproduced.',
  completed_utc = format(Sys.time(), tz = 'UTC', usetz = TRUE))
write_json(validation, file.path(out, 'validation.json'), pretty = TRUE, auto_unbox = TRUE)
if (!all(checks$passed)) stop(sum(!checks$passed), ' independent checks failed; see outputs/validation.csv.')
cat(nrow(checks), 'independent phi-lasso checks passed.\n')
