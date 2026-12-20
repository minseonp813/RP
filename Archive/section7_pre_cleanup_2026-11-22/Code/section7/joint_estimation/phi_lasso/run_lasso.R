#!/usr/bin/env Rscript
# Predict pair-wave transparency with class-grouped Gaussian lasso.
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", VECLIB_MAXIMUM_THREADS = "1")
suppressPackageStartupMessages({library(glmnet); library(dplyr); library(jsonlite)})
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
root <- dirname(normalizePath(script))
started <- Sys.time()
out <- file.path(root, "outputs")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root, "logs"), recursive = TRUE, showWarnings = FALSE)
seed <- 20261122L
repetitions <- 50L
rules <- c("lambda_min", "lambda_1se")

make_folds <- function(classes, k, seed) {
  set.seed(seed)
  values <- sample(sort(unique(as.character(classes))))
  setNames(rep(seq_len(k), length.out = length(values)), values)
}

# Indicator definitions use missingness alone. Duplicate missingness patterns
# share one technical flag; imputation values are learned only from training.
missing_spec <- function(x) {
  variables <- names(x)[colSums(is.na(x)) > 0 & colSums(is.na(x)) < nrow(x)]
  if (!length(variables)) return(character())
  patterns <- vapply(variables, function(v) paste(as.integer(is.na(x[[v]])), collapse = ""), character(1))
  variables[!duplicated(patterns)]
}

fit_imputer <- function(x, missing_variables) {
  medians <- vapply(x, function(v) if (all(is.na(v))) 0 else median(v, na.rm = TRUE), numeric(1))
  list(medians = medians, missing_variables = missing_variables)
}

transform_x <- function(x, imputer) {
  values <- as.matrix(x)
  storage.mode(values) <- "double"
  missing <- is.na(values)
  for (j in seq_len(ncol(values))) values[missing[, j], j] <- imputer$medians[j]
  if (length(imputer$missing_variables)) {
    flags <- 1 * missing[, imputer$missing_variables, drop = FALSE]
    colnames(flags) <- paste0("missing__", imputer$missing_variables)
    values <- cbind(values, flags)
  }
  stopifnot(all(is.finite(values)))
  values
}

fit_path <- function(x, y, traits, missing_variables, lambda = NULL) {
  imputer <- fit_imputer(x, missing_variables)
  matrix <- transform_x(x, imputer)
  penalty <- as.numeric(colnames(matrix) %in% traits)
  model <- glmnet(matrix, y, alpha = 1, family = "gaussian", standardize = TRUE,
                  penalty.factor = penalty, lambda = lambda, nlambda = 100L,
                  control = list(thresh = 1e-9, maxit = 100000L))
  list(model = model, imputer = imputer, penalty = penalty)
}

predict_path <- function(fit, x, lambda) {
  as.matrix(predict(fit$model, newx = transform_x(x, fit$imputer), s = lambda))
}

cv_lasso <- function(x, y, classes, folds, traits, missing_variables) {
  full <- fit_path(x, y, traits, missing_variables)
  lambda <- full$model$lambda
  fold_id <- unname(folds[as.character(classes)])
  k <- length(unique(fold_id))
  fold_mse <- matrix(NA_real_, k, length(lambda))
  fold_n <- integer(k)
  for (fold in seq_len(k)) {
    test <- fold_id == fold
    fit <- fit_path(x[!test, , drop = FALSE], y[!test], traits, missing_variables, lambda)
    prediction <- predict_path(fit, x[test, , drop = FALSE], lambda)
    fold_mse[fold, ] <- colMeans((prediction - y[test])^2)
    fold_n[fold] <- sum(test)
  }
  weights <- fold_n / sum(fold_n)
  cvm <- drop(crossprod(weights, fold_mse))
  cvse <- sqrt(drop(crossprod(weights, sweep(fold_mse, 2, cvm)^2)) / (k - 1L))
  minimum <- which.min(cvm)
  conservative <- which(cvm <= cvm[minimum] + cvse[minimum])[1L]
  selected <- c(lambda_min = lambda[minimum], lambda_1se = lambda[conservative])
  stopifnot(all(is.finite(cvm)), all(is.finite(cvse)), selected["lambda_1se"] >= selected["lambda_min"])
  list(fit = full, lambda = selected, curve = data.frame(lambda, cvm, cvse),
       fold_mse = fold_mse, fold_n = fold_n, folds = folds)
}

coefficients_at <- function(fit, lambda, traits) {
  values <- as.matrix(coef(fit$model, s = lambda))[, 1L]
  values[traits]
}

audit_folds <- function(orientation, phase, repeat_id, classes, folds, outer_fold = NA_integer_) {
  bind_rows(lapply(sort(unique(folds)), function(fold) {
    train <- names(folds)[folds != fold]
    validation <- names(folds)[folds == fold]
    stopifnot(!length(intersect(train, validation)))
    data.frame(orientation, phase, repeat_id, outer_fold, fold,
      training_classes = paste(sort(train), collapse = ","),
      validation_classes = paste(sort(validation), collapse = ","),
      class_overlap = length(intersect(train, validation)),
      training_n = sum(!as.character(classes) %in% validation),
      validation_n = sum(as.character(classes) %in% validation))
  }))
}

technical_baseline <- function(train_x, test_x, train_y, imputer) {
  train <- transform_x(train_x, imputer)
  test <- transform_x(test_x, imputer)
  flags <- grepl("^missing__", colnames(train))
  training <- cbind(intercept = 1, train[, flags, drop = FALSE])
  testing <- cbind(intercept = 1, test[, flags, drop = FALSE])
  fit <- lm.fit(training, train_y)
  coefficients <- fit$coefficients
  coefficients[is.na(coefficients)] <- 0
  drop(testing %*% coefficients)
}

data_path <- file.path(root, "data/analysis_data.rds")
datasets <- readRDS(data_path)
dictionary <- read.csv(file.path(root, "data/variable_dictionary.csv"), stringsAsFactors = FALSE)
traits <- dictionary$variable
stopifnot(length(traits) == 46L, !anyDuplicated(traits))
first <- datasets[[1L]]
first <- first[!is.na(first$phi_hat), ]
outer_folds <- make_folds(first$class, 10L, seed + 10000L)
all_coefficients <- all_curves <- all_predictions <- all_audits <- all_repeats <- all_summary <- list()
fitted_models <- list()

for (orientation in names(datasets)) {
  cat("Orientation:", orientation, "\n")
  data <- datasets[[orientation]]
  data <- data[!is.na(data$phi_hat), ]
  data$class <- as.character(data$class)
  stopifnot(nrow(data) == 1244L, !anyDuplicated(data[c("group_id", "post")]),
            all(data$phi_hat >= 0 & data$phi_hat <= 1),
            setequal(data$class, first$class))
  x <- as.data.frame(data[, traits])
  x[] <- lapply(x, as.numeric)
  y <- data$phi_hat
  missing_variables <- missing_spec(x)
  folds <- make_folds(data$class, 10L, seed)
  selected <- cv_lasso(x, y, data$class, folds, traits, missing_variables)
  all_curves[[orientation]] <- cbind(orientation, selected$curve)
  all_audits[[paste0(orientation, "_full")]] <- audit_folds(orientation, "full_cv", 0L, data$class, folds)
  full_x <- transform_x(x, selected$fit$imputer)
  sd_x <- apply(full_x[, traits, drop = FALSE], 2L, sd)

  repeat_rows <- list()
  for (r in seq_len(repetitions)) {
    repeated_folds <- make_folds(data$class, 10L, seed + r)
    repeated <- cv_lasso(x, y, data$class, repeated_folds, traits, missing_variables)
    for (rule in rules) {
      b <- coefficients_at(repeated$fit, repeated$lambda[[rule]], traits)
      repeat_rows[[paste(r, rule)]] <- data.frame(orientation, repeat_id = r, rule,
        variable = traits, lambda = repeated$lambda[[rule]], coefficient = unname(b),
        selected = abs(b) > 1e-8)
    }
    all_audits[[paste(orientation, "repeat", r)]] <- audit_folds(orientation, "repeated_cv", r, data$class, repeated_folds)
    if (r %% 10L == 0L) cat("  Repeated CV:", r, "of", repetitions, "\n")
  }
  repeated_coefficients <- bind_rows(repeat_rows)
  stability <- repeated_coefficients |>
    group_by(rule, variable) |>
    summarise(selection_frequency = mean(selected),
      sign_consistency = if (any(selected)) max(mean(coefficient[selected] > 0), mean(coefficient[selected] < 0)) else NA_real_,
      .groups = "drop")
  all_repeats[[orientation]] <- repeated_coefficients
  for (rule in rules) {
    b <- coefficients_at(selected$fit, selected$lambda[[rule]], traits)
    coefficients <- data.frame(orientation, rule, variable = traits, coefficient = unname(b),
      standardized_coefficient = unname(b * sd_x), selected = abs(b) > 1e-8)
    all_coefficients[[paste(orientation, rule)]] <- left_join(coefficients, stability, by = c("rule", "variable"))
  }

  prediction_rows <- list()
  for (outer in seq_len(10L)) {
    held_out <- unname(outer_folds[data$class]) == outer
    inner_folds <- make_folds(data$class[!held_out], 5L, seed + 10000L + outer)
    tuned <- cv_lasso(x[!held_out, , drop = FALSE], y[!held_out], data$class[!held_out], inner_folds, traits, missing_variables)
    baseline_mean <- mean(y[!held_out])
    baseline_missing <- technical_baseline(x[!held_out, , drop = FALSE], x[held_out, , drop = FALSE], y[!held_out], tuned$fit$imputer)
    for (rule in rules) {
      prediction_rows[[paste(outer, rule)]] <- cbind(data[held_out, c("group_id", "post", "class", "phi_hat")],
        data.frame(orientation, rule, outer_fold = outer, lambda = tuned$lambda[[rule]],
          prediction = drop(predict_path(tuned$fit, x[held_out, , drop = FALSE], tuned$lambda[[rule]])),
          baseline_mean, baseline_missing))
    }
    all_audits[[paste(orientation, "inner", outer)]] <- audit_folds(orientation, "nested_inner", 0L, data$class[!held_out], inner_folds, outer)
  }
  all_audits[[paste0(orientation, "outer")]] <- audit_folds(orientation, "nested_outer", 0L, data$class, outer_folds)
  predictions <- bind_rows(prediction_rows)
  all_predictions[[orientation]] <- predictions
  for (rule in rules) {
    p <- predictions[predictions$rule == rule, ]
    error <- sum((p$prediction - p$phi_hat)^2)
    all_summary[[paste(orientation, rule)]] <- data.frame(orientation, rule,
      n = nrow(data), pairs = n_distinct(data$group_id), classes = n_distinct(data$class),
      lambda = selected$lambda[[rule]],
      n_selected = sum(abs(coefficients_at(selected$fit, selected$lambda[[rule]], traits)) > 1e-8),
      nested_mse = error / nrow(p), nested_rmse = sqrt(error / nrow(p)),
      r2_mean_baseline = 1 - error / sum((p$baseline_mean - p$phi_hat)^2),
      r2_missing_baseline = 1 - error / sum((p$baseline_missing - p$phi_hat)^2),
      r2_overall = 1 - error / sum((p$phi_hat - mean(p$phi_hat))^2),
      prediction_outside_unit_interval = mean(p$prediction < 0 | p$prediction > 1))
  }
  fitted_models[[orientation]] <- list(fit = selected$fit, lambda = selected$lambda,
    traits = traits, missing_variables = missing_variables, cv = selected,
    sd_x = sd_x, outcome_mean = mean(y))
}

outputs <- list(coefficients = bind_rows(all_coefficients), cv_curves = bind_rows(all_curves),
  nested_predictions = bind_rows(all_predictions), fold_audit = bind_rows(all_audits),
  repeat_coefficients = bind_rows(all_repeats), model_summary = bind_rows(all_summary))
for (name in names(outputs)) write.csv(outputs[[name]], file.path(out, paste0(name, ".csv")), row.names = FALSE)
saveRDS(fitted_models, file.path(out, "fitted_models.rds"))
metadata <- list(seed = seed, repetitions = repetitions, alpha = 1,
  primary_orientation = "higher_ccei", orientations = names(datasets),
  candidates = traits, fixed_effects = "none", standardize = TRUE,
  outcome = "joint phi_hat; retain endpoints, exclude only missing estimates",
  imputation = "training-fold medians; missingness indicators unpenalized; duplicate indicator patterns share a flag",
  full_cv = "10 class-grouped folds", nested_cv = "10 outer class folds, 5 inner class folds",
  lambda_1se = "largest lambda with CV MSE no larger than minimum MSE plus its one-standard-error estimate",
  cv_se = "sqrt(weighted mean squared deviation of fold MSEs / (K - 1))",
  coefficient_scale = "raw phi units; standardized coefficient is raw coefficient times full-data imputed predictor SD",
  selection_frequency = "share of 50 repeated CV assignments selecting a predictor; descriptive, not an inclusion probability",
  sign_consistency = "share of nonzero repetitions with the more common sign",
  technical_missing_indicators = lapply(fitted_models, function(x) x$missing_variables),
  input_md5 = as.list(tools::md5sum(c(data_path, file.path(root, "data/variable_dictionary.csv")))),
  source_md5 = unname(tools::md5sum(normalizePath(script))),
  started_utc = format(started, tz = "UTC", usetz = TRUE),
  completed_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  elapsed_seconds = as.numeric(difftime(Sys.time(), started, units = "secs")))
write_json(metadata, file.path(out, "run_metadata.json"), pretty = TRUE, auto_unbox = TRUE, digits = NA)
writeLines(capture.output(sessionInfo()), file.path(root, "logs/session_info.txt"))
cat("Completed lasso for", length(datasets), "orientations.\n")
print(outputs$model_summary)
