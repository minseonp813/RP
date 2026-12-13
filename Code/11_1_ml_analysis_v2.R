#!/usr/bin/env Rscript
# Class-held-out ML ranking and CLAN for actual distance, controlling for M.
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
if (length(script) == 1L) setwd(dirname(normalizePath(script)))
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", VECLIB_MAXIMUM_THREADS = "1")
packages <- c("haven", "dplyr", "caret", "glmnet", "gbm", "randomForest", "nnet",
              "fixest", "sandwich", "ggplot2", "digest", "jsonlite", "xtable")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) stop("Missing R packages: ", paste(missing_packages, collapse = ", "))
suppressPackageStartupMessages({ library(dplyr); library(ggplot2) })
fixest::setFixest_nthreads(1)

smoke <- identical(Sys.getenv("ML_SMOKE", "0"), "1")
sim <- as.integer(Sys.getenv("ML_SIM", if (smoke) "2" else "250"))
workers <- as.integer(Sys.getenv("ML_WORKERS", "12"))
stopifnot(sim >= 1L, workers >= 1L)
pilot <- smoke || sim != 250L
output_root <- Sys.getenv("ML_OUTPUT_ROOT", if (pilot) "results/ML_smoke" else "results")
output_root <- normalizePath(output_root, mustWork = FALSE)
if (pilot && identical(output_root, normalizePath("results")))
  stop("Pilot/smoke runs must use a separate ML_OUTPUT_ROOT.")
table_dir <- file.path(output_root, "tables/ML")
figure_dir <- file.path(output_root, "figures/ML")
model_dir <- file.path(output_root, "ML")
for (path in c(table_dir, figure_dir, model_dir, file.path(model_dir, "RData"), file.path(model_dir, "logs")))
  dir.create(path, recursive = TRUE, showWarnings = FALSE)

alpha <- .05
methods <- c("glmnet", "gbm", "pcaNNet", "rf")
method_labels <- c(glmnet = "Elastic Net", gbm = "Boosting", pcaNNet = "Neural Net", rf = "Random Forest")
tuning <- list(
  glmnet = expand.grid(alpha = c(0, .25, .5, .75, 1), lambda = 10^seq(-5, 1, length.out = 100)),
  gbm = expand.grid(interaction.depth = c(1, 2, 3), n.trees = c(100, 300, 600),
                    shrinkage = c(.03, .1), n.minobsinnode = 10),
  pcaNNet = expand.grid(size = c(1, 3, 5), decay = c(.001, .01, .1)),
  rf = data.frame(mtry = 5L))
if (smoke) {
  tuning$glmnet <- expand.grid(alpha = c(0, 1), lambda = 10^seq(-4, 0, length.out = 10))
  tuning$gbm <- expand.grid(interaction.depth = 1L, n.trees = c(50, 100), shrinkage = .1, n.minobsinnode = 10)
  tuning$pcaNNet <- expand.grid(size = 1L, decay = .1)
}
settings <- list(outcome = "Ihat_ig", treatment = "HighCCEI_both_high", benchmark = "M_ccei",
  methods = methods, tuning = tuning, rf_trees = if (smoke) 50L else 1000L,
  nnet_maxit = 1000L, correction_grid = expand.grid(size = 1:5, decay = .1),
  correction_maxit = 100L, outer_split = "class: two thirds training, one third holdout",
  inner_cv = "two class-grouped folds repeated twice", quintiles = 5L,
  interpretation = "Descriptive conditional heterogeneity; prevalence is a working normalization, not a randomized propensity",
  split_confidence_level = .975, aggregate_confidence_level = .95,
  p_adjustment = "min(1, 4 * min(median(left-tail p), median(right-tail p)))",
  smoke = smoke, pilot = pilot)

raw_data <- as.data.frame(haven::read_dta("data/panel_individual.dta"))
raw_data$row_id <- seq_len(nrow(raw_data))
raw_data$class <- as.character(raw_data$class)
raw_data$malepair_01 <- as.numeric(raw_data$male_i == 0 & raw_data$male_j == 1)
raw_data$malepair_10 <- as.numeric(raw_data$male_i == 1 & raw_data$male_j == 0)
raw_data$malepair_11 <- as.numeric(raw_data$male_i == 1 & raw_data$male_j == 1)
raw_data$friendship_oneway <- as.numeric(raw_data$friendship == 1)
raw_data$friendship_mutual <- as.numeric(raw_data$friendship == 2)
group1 <- c("mathscore_i", "mathscore_diff", "outgoing_i", "outgoing_diff", "opened_i", "opened_diff",
  "agreeable_i", "agreeable_diff", "conscientious_i", "conscientious_diff", "stable_i", "stable_diff")
group2 <- c("height_i", "height_diff", "inclass_n_friends_i", "inclass_n_diff", "inclass_popularity_i", "inclass_popularity_diff")
class_stems <- c("pblclass_horizontal", "teacher_induce", "peer_sociable", "peer_fair", "peer_helpful",
  "peer_selfish", "peer_reciprocal", "class_sociable", "class_belonged", "class_outcast", "class_harass")
group3 <- c("post", as.vector(rbind(paste0(class_stems, "_i"), paste0(class_stems, "_diff"))))
dummies <- c("malepair_01", "malepair_10", "malepair_11", "friendship_oneway", "friendship_mutual")
traits <- c(group1, group2, dummies, group3)
# CCEI itself and its signed gap are excluded: the gap defines the indicator.
nuisance <- c("M_ccei", "RA_i", "RA_diff", "corner_share_i", "corner_share_diff", "mid_share_i", "mid_share_diff")
base_controls <- unique(c(nuisance, traits))
missing_flags <- intersect(paste0(setdiff(base_controls, c("post", dummies, "M_ccei")), "_missing"), names(raw_data))
controls <- unique(c(base_controls, missing_flags))
required <- c("row_id", "id", "group_id", "post", "class", settings$outcome, settings$treatment, controls)
stopifnot(all(required %in% names(raw_data)))
for (v in c(settings$outcome, settings$treatment, controls)) raw_data[[v]] <- as.numeric(raw_data[[v]])
analysis_data <- raw_data[complete.cases(raw_data[, required]), required]
stopifnot(nrow(analysis_data) == 2560L, length(unique(analysis_data$class)) == 64L,
  all(analysis_data$HighCCEI_both_high %in% 0:1), !anyNA(analysis_data$M_ccei))
constant_controls <- controls[vapply(analysis_data[, controls, drop = FALSE], function(x) length(unique(x)) < 2L, logical(1))]
controls <- setdiff(controls, constant_controls)
mm <- model.matrix(reformulate(controls), analysis_data)
qr_mm <- qr(mm, tol = 1e-9)
independent <- colnames(mm)[sort(qr_mm$pivot[seq_len(qr_mm$rank)])]
removed_controls <- setdiff(controls, independent)
controls <- intersect(controls, independent)
traits <- setdiff(traits, constant_controls)
stopifnot("M_ccei" %in% controls)
pbar <- mean(analysis_data$HighCCEI_both_high)
write.csv(analysis_data[, c("row_id", "id", "group_id", "post", "class", "Ihat_ig", "HighCCEI_both_high", "M_ccei")],
          file.path(model_dir, "analysis_sample.csv"), row.names = FALSE)
settings$controls <- controls
settings$clan_variables <- traits
settings$removed_controls <- c(constant_controls, removed_controls)
settings$prevalence <- pbar
signature <- digest::digest(list(input = tools::md5sum("data/panel_individual.dta"),
  source = if (length(script) == 1L) tools::md5sum(basename(script)) else NA_character_,
  settings = settings[setdiff(names(settings), "pilot")]), algo = "sha256")
checkpoint_dir <- file.path(model_dir, "checkpoints", substr(signature, 1L, 16L))
dir.create(checkpoint_dir, recursive = TRUE, showWarnings = FALSE)
metadata <- c(settings, list(signature = signature, splits = sim, workers = workers,
  input = normalizePath("data/panel_individual.dta"), input_md5 = unname(tools::md5sum("data/panel_individual.dta")),
  observations = nrow(analysis_data), classes = length(unique(analysis_data$class)),
  started_utc = format(Sys.time(), tz = "UTC", usetz = TRUE), completed = FALSE))
jsonlite::write_json(metadata, file.path(model_dir, "run_metadata.json"), pretty = TRUE, auto_unbox = TRUE, digits = NA)

# Each resampling index is built on the exact treatment/control training frame.
cv_control <- function(data, method = "repeatedcv") {
  if (method == "none") return(caret::trainControl(method = "none", allowParallel = FALSE))
  index <- list()
  for (repeat_id in 1:2) {
    classes <- sample(unique(data$class))
    fold <- rep(1:2, length.out = length(classes))
    for (k in 1:2) index[[paste0("Fold", k, ".Rep", repeat_id)]] <- which(!data$class %in% classes[fold == k])
  }
  caret::trainControl(method = "repeatedcv", number = 2, repeats = 2, index = index,
    allowParallel = FALSE, selectionFunction = "best", returnResamp = "none")
}
fit_learner <- function(data, method, response = "Ihat_ig", correction = FALSE) {
  rhs <- paste(controls, collapse = " + ")
  if (method == "glmnet") rhs <- paste0("(", rhs, ")^2")
  grid <- if (correction) settings$correction_grid else settings$tuning[[method]]
  control <- cv_control(data, if (method == "rf") "none" else "repeatedcv")
  audit <- dplyr::bind_rows(lapply(names(control$index), function(fold) {
    training <- control$index[[fold]]
    validation <- setdiff(seq_len(nrow(data)), training)
    train_classes <- sort(unique(data$class[training]))
    validation_classes <- sort(unique(data$class[validation]))
    overlap <- length(intersect(train_classes, validation_classes))
    stopifnot(overlap == 0L)
    data.frame(fold = fold, training_rows = length(training), validation_rows = length(validation),
      training_classes = paste(train_classes, collapse = ","),
      validation_classes = paste(validation_classes, collapse = ","), class_overlap = overlap)
  }))
  arguments <- list(form = as.formula(paste(response, "~", rhs)), data = data, method = method,
    trControl = control, preProcess = c("zv", "range"), tuneGrid = grid)
  if (method == "gbm") arguments$verbose <- FALSE
  if (method == "rf") arguments$ntree <- settings$rf_trees
  if (method %in% c("pcaNNet", "nnet")) arguments <- c(arguments,
    list(linout = TRUE, trace = FALSE, MaxNWts = 100000,
         maxit = if (correction) settings$correction_maxit else settings$nnet_maxit))
  fit <- suppressWarnings(do.call(caret::train, arguments))
  attr(fit, "class_cv_audit") <- audit
  fit
}

# Split intervals use 97.5% coverage; median bounds have nominal 95% coverage.
contrast_stats <- function(coefficients, covariance, contrast, df) {
  v <- setNames(rep(0, length(coefficients)), names(coefficients))
  stopifnot(all(names(contrast) %in% names(v)))
  v[names(contrast)] <- contrast
  b <- sum(v * coefficients)
  variance <- drop(t(v) %*% covariance %*% v)
  if (!is.finite(variance) || variance < -1e-10) stop("Invalid class-clustered covariance")
  se <- sqrt(max(0, variance))
  statistic <- if (se > 0) b / se else if (b == 0) 0 else sign(b) * Inf
  critical <- qt(1 - alpha / 4, df)
  c(estimate = b, low = b - critical * se, high = b + critical * se,
    p_left = pt(statistic, df), p_right = pt(-statistic, df))
}
fe_stats <- function(fit, contrast, df) contrast_stats(coef(fit), vcov(fit), contrast, df)
stat_row <- function(stat) as.data.frame(as.list(stat), check.names = FALSE)

run_job <- function(split_id, learner) {
  checkpoint <- file.path(checkpoint_dir, sprintf("split_%03d_%s.rds", split_id, learner))
  if (file.exists(checkpoint)) {
    cached <- readRDS(checkpoint)
    if (isTRUE(cached$complete) && identical(cached$signature, signature)) return(checkpoint)
  }
  started <- proc.time()[[3]]
  # The outer assignment is identical for all four learners in a split.
  set.seed(1211L + split_id)
  classes <- sample(sort(unique(analysis_data$class)))
  train_classes <- classes[seq_len(floor(length(classes) * 2 / 3))]
  train <- analysis_data[analysis_data$class %in% train_classes, ]
  test <- analysis_data[!analysis_data$class %in% train_classes, ]
  stopifnot(!length(intersect(train$class, test$class)))
  set.seed(100000L + 100L * split_id + match(learner, methods))
  fit1 <- fit_learner(train[train$HighCCEI_both_high == 1L, ], learner)
  fit0 <- fit_learner(train[train$HighCCEI_both_high == 0L, ], learner)
  B <- as.numeric(predict(fit0, newdata = test))
  S <- as.numeric(predict(fit1, newdata = test)) - B
  B_train <- as.numeric(predict(fit0, newdata = train))
  S_train <- as.numeric(predict(fit1, newdata = train)) - B_train
  train$score_residual <- (train$Ihat_ig - B_train - pbar * S_train) /
    (train$HighCCEI_both_high - mean(train$HighCCEI_both_high)) - S_train
  correction <- fit_learner(train, "nnet", response = "score_residual", correction = TRUE)
  test$B <- B
  test$S <- S + as.numeric(predict(correction, newdata = test))
  stopifnot(all(is.finite(test$B)), all(is.finite(test$S)), var(test$S) > 1e-14)
  test$quintile <- pmin(5L, ceiling(5L * rank(test$S, ties.method = "random") / nrow(test)))
  for (k in 1:5) test[[paste0("G", k)]] <- (test$HighCCEI_both_high - pbar) * (test$quintile == k)
  df <- length(unique(test$class)) - 1L
  gates_fit <- fixest::feols(Ihat_ig ~ M_ccei + B + S + G1 + G2 + G3 + G4 + G5 | class,
    data = test, vcov = ~class, notes = FALSE,
    ssc = fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, t.df = "min"))
  gates <- dplyr::bind_rows(lapply(1:5, function(k)
    cbind(quintile = k, stat_row(fe_stats(gates_fit, setNames(1, paste0("G", k)), df)))))
  stopifnot(all(is.finite(gates$estimate)), all(gates$high > gates$low))
  extreme <- stat_row(fe_stats(gates_fit, c(G5 = 1, G1 = -1), df))
  test$d_ort <- test$HighCCEI_both_high - pbar
  test$S_ort <- test$d_ort * (test$S - mean(test$S))
  blp_fit <- fixest::feols(Ihat_ig ~ M_ccei + B + S + d_ort + S_ort | class,
    data = test, vcov = ~class, notes = FALSE,
    ssc = fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, t.df = "min"))
  blp <- dplyr::bind_rows(lapply(c("d_ort", "S_ort"), function(term)
    cbind(term = term, stat_row(fe_stats(blp_fit, setNames(1, term), df)))))
  stopifnot(all(is.finite(blp$estimate)), all(blp$high > blp$low),
    "M_ccei" %in% names(coef(gates_fit)), "M_ccei" %in% names(coef(blp_fit)))
  extremes <- test[test$quintile %in% c(1L, 5L), ]
  extremes$h <- as.numeric(extremes$quintile == 5L)
  extremes$l <- as.numeric(extremes$quintile == 1L)
  clan_df <- length(unique(extremes$class)) - 1L
  clan <- dplyr::bind_rows(lapply(traits, function(variable) {
    fit <- lm(reformulate(c("h", "l"), response = variable, intercept = FALSE), data = extremes)
    covariance <- sandwich::vcovCL(fit, cluster = extremes$class, type = "HC1", cadjust = TRUE)
    dplyr::bind_rows(lapply(c("less", "more", "difference"), function(group) {
      contrast <- switch(group, less = c(h = 1), more = c(l = 1), difference = c(h = 1, l = -1))
      cbind(variable = variable, group = group,
        stat_row(contrast_stats(coef(fit), covariance, contrast, clan_df)))
    }))
  }))
  result <- list(complete = TRUE, signature = signature, split = split_id, learner = learner,
    gates = gates, extreme = extreme, blp = blp, clan = clan,
    criteria = c(gates_score = mean(gates$estimate^2),
      blp_score = abs(blp$estimate[blp$term == "S_ort"]) * sd(test$S)),
    scores = test[, c("row_id", "S", "quintile")],
    outer_audit = data.frame(class = classes, role = ifelse(classes %in% train_classes, "training", "holdout")),
    inner_audit = dplyr::bind_rows(lapply(c("treated", "control", "correction"), function(stage) {
      fit <- switch(stage, treated = fit1, control = fit0, correction = correction)
      audit <- attr(fit, "class_cv_audit")
      if (!nrow(audit)) return(NULL)
      cbind(stage = stage, audit)
    })),
    regression_terms = dplyr::bind_rows(
      data.frame(stage = "GATES", term = names(coef(gates_fit))),
      data.frame(stage = "BLP", term = names(coef(blp_fit)))) ,
    diagnostics = c(train_n = nrow(train), test_n = nrow(test), train_classes = length(train_classes),
      test_classes = df + 1L, clan_classes = clan_df + 1L), seconds = proc.time()[[3]] - started)
  temporary <- paste0(checkpoint, ".tmp")
  saveRDS(result, temporary)
  stopifnot(file.rename(temporary, checkpoint))
  cat(sprintf("%s split=%03d learner=%s completed seconds=%.1f\n", format(Sys.time(), tz = "UTC", usetz = TRUE), split_id, learner, result$seconds))
  checkpoint
}

jobs <- expand.grid(split = seq_len(sim), learner = methods, stringsAsFactors = FALSE)
cat("ML run:", nrow(jobs), "split/learner jobs;", workers, "workers; output", output_root, "\n")
# Forked jobs use pipes rather than localhost sockets, which are unavailable
# in the managed runtime. Each job sets its own deterministic seed.
job_results <- parallel::mclapply(seq_len(nrow(jobs)), function(job) {
  tryCatch(run_job(jobs$split[job], jobs$learner[job]), error = identity)
}, mc.cores = min(workers, nrow(jobs)), mc.preschedule = FALSE, mc.set.seed = FALSE)
failed <- vapply(job_results, inherits, logical(1), what = "error")
if (any(failed)) {
  failures <- jobs[failed, ]
  failures$error <- vapply(job_results[failed], conditionMessage, character(1))
  write.csv(failures, file.path(model_dir, "logs/failed_jobs.csv"), row.names = FALSE)
  stop(sum(failed), " ML jobs failed; successful checkpoints retained. See ML/logs/failed_jobs.csv.")
}
results <- lapply(job_results, readRDS)
stopifnot(length(results) == sim * length(methods), all(vapply(results, function(x) identical(x$signature, signature), logical(1))))
combine <- function(slot) dplyr::bind_rows(lapply(results, function(x)
  cbind(outcome = settings$outcome, learner = x$learner, split = x$split, x[[slot]])))
aggregate_stats <- function(x, groups) x |>
  group_by(across(all_of(groups))) |>
  summarise(across(c(estimate, low, high, p_left, p_right), median), splits = n(), .groups = "drop") |>
  mutate(p_adjusted = pmin(1, 4 * pmin(p_left, p_right))) |>
  select(-p_left, -p_right)
gates_estimates <- aggregate_stats(combine("gates"), c("outcome", "learner", "quintile"))
blp_estimates <- aggregate_stats(combine("blp"), c("outcome", "learner", "term"))
extreme_estimates <- aggregate_stats(combine("extreme"), c("outcome", "learner"))
clan_long <- aggregate_stats(combine("clan"), c("outcome", "learner", "variable", "group"))
stopifnot(all(gates_estimates$splits == sim), all(blp_estimates$splits == sim), all(clan_long$splits == sim))
clan_estimates <- dplyr::bind_rows(lapply(methods, function(learner) dplyr::bind_rows(lapply(traits, function(variable) {
  z <- filter(clan_long, .data$learner == .env$learner, .data$variable == .env$variable)
  less <- filter(z, group == "less"); more <- filter(z, group == "more"); difference <- filter(z, group == "difference")
  data.frame(outcome = settings$outcome, learner = learner, variable = variable,
    less_aligned_mean = less$estimate, less_aligned_low = less$low, less_aligned_high = less$high,
    more_aligned_mean = more$estimate, more_aligned_low = more$low, more_aligned_high = more$high,
    difference = difference$estimate, low = difference$low, high = difference$high,
    p_adjusted = difference$p_adjusted, stringsAsFactors = FALSE)
}))))
stopifnot(nrow(clan_estimates) == length(methods) * length(traits),
  !anyDuplicated(clan_estimates[c("outcome", "learner", "variable")]),
  all(is.finite(as.matrix(clan_estimates[, 4:13]))))
learner_criteria <- dplyr::bind_rows(lapply(results, function(x)
  data.frame(learner = x$learner, gates_score = x$criteria[["gates_score"]], blp_score = x$criteria[["blp_score"]]))) |>
  group_by(learner) |> summarise(across(c(gates_score, blp_score), median), .groups = "drop")
best_gates <- order(-learner_criteria$gates_score)
best_blp <- order(-learner_criteria$blp_score)
best <- unique(c(best_gates[1L], best_blp[1L], best_blp[2L]))[1:2]
selected_learners <- learner_criteria$learner[best]
learner_criteria$selected <- learner_criteria$learner %in% selected_learners
scores <- combine("scores") |>
  group_by(learner, row_id) |> summarise(het_score = mean(S), held_out_splits = n(), .groups = "drop")
score_best <- filter(scores, learner == selected_learners[1L]) |> select(row_id, het_score)
score_gbm <- filter(scores, learner == "gbm") |> select(row_id, het_score_boosting = het_score)
data_scored <- raw_data |> left_join(score_best, by = "row_id") |> left_join(score_gbm, by = "row_id")
attr(data_scored$het_score, "description") <- "Mean class-held-out score; no full-sample in-sample refit"

write.csv(clan_estimates, file.path(table_dir, "clan_estimates.csv"), row.names = FALSE)
write.csv(gates_estimates, file.path(table_dir, "gates_estimates.csv"), row.names = FALSE)
write.csv(blp_estimates, file.path(table_dir, "blp_estimates.csv"), row.names = FALSE)
write.csv(extreme_estimates, file.path(table_dir, "gates_extreme_difference.csv"), row.names = FALSE)
write.csv(learner_criteria, file.path(table_dir, "learner_criteria.csv"), row.names = FALSE)
write.csv(scores, file.path(model_dir, "oos_scores.csv"), row.names = FALSE)
write.csv(combine("outer_audit"), file.path(model_dir, "outer_split_audit.csv"), row.names = FALSE)
write.csv(combine("inner_audit"), file.path(model_dir, "inner_cv_audit.csv"), row.names = FALSE)
write.csv(combine("regression_terms"), file.path(model_dir, "regression_terms.csv"), row.names = FALSE)
for (name in c("Table2", "Table3", "Table4-1", "Table5")) {
  table <- switch(name, Table2 = learner_criteria, Table3 = blp_estimates, `Table4-1` = gates_estimates, Table5 = clan_estimates)
  print(xtable::xtable(table), file = file.path(table_dir, paste0(name, ".txt")), include.rownames = FALSE)
}
save(data_scored, file = file.path(model_dir, "RData/data_with_het_score.RData"))
save(gates_estimates, blp_estimates, clan_estimates, extreme_estimates, learner_criteria,
  selected_learners, settings, signature, file = file.path(model_dir, "RData/datas.RData"))
gates_plot <- filter(gates_estimates, learner %in% selected_learners) |>
  mutate(learner = factor(learner, levels = selected_learners, labels = unname(method_labels[selected_learners])))
p <- ggplot(gates_plot, aes(quintile, estimate)) +
  geom_hline(yintercept = 0, colour = "grey70") + geom_errorbar(aes(ymin = low, ymax = high), width = .15) +
  geom_point(size = 2) + facet_wrap(~learner) + theme_minimal(base_size = 12) +
  labs(x = "Predicted-effect quintile (1 = more aligned; 5 = less aligned)", y = "Higher-CCEI coefficient",
    caption = "Class-held-out rankings; class-clustered split inference; median aggregation.")
ggsave(file.path(figure_dir, "Figure4.pdf"), p, width = 8, height = 4.5)
metadata$completed <- TRUE
metadata$completed_utc <- format(Sys.time(), tz = "UTC", usetz = TRUE)
metadata$selected_learners <- selected_learners
metadata$checkpoint_directory <- checkpoint_dir
metadata$checkpoint_count <- length(results)
durations <- vapply(results, `[[`, numeric(1), "seconds")
metadata$job_seconds <- list(minimum = min(durations), median = median(durations), maximum = max(durations), total = sum(durations))
metadata$seconds_by_learner <- lapply(methods, function(learner) {
  x <- durations[vapply(results, `[[`, character(1), "learner") == learner]
  list(learner = learner, minimum = min(x), median = median(x), maximum = max(x))
})
metadata$score_description <- "Averaged out-of-sample class-held-out scores; no full-sample score refit"
jsonlite::write_json(metadata, file.path(model_dir, "run_metadata.json"), pretty = TRUE, auto_unbox = TRUE, digits = NA)
writeLines(capture.output(sessionInfo()), file.path(model_dir, "logs/session_info.txt"))
cat("Completed", sim, "splits for each of", length(methods), "learners.\n")
