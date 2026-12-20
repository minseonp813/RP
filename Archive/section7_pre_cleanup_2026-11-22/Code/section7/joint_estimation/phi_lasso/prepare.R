#!/usr/bin/env Rscript
# Pair-wave survey features for prediction of jointly estimated transparency.
suppressPackageStartupMessages({ library(haven); library(dplyr); library(jsonlite) })
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
root <- dirname(normalizePath(script))
code <- dirname(dirname(dirname(root)))
for (folder in c("data", "outputs", "logs"))
  dir.create(file.path(root, folder), recursive = TRUE, showWarnings = FALSE)

paths <- c(panel = file.path(code, "data/panel_individual.dta"),
           ml_metadata = file.path(code, "results/ML/run_metadata.json"),
           pair_estimates = file.path(dirname(root), "results/pair_estimates.csv"),
           member_estimates = file.path(dirname(root), "results/member_estimates.csv"),
           fit_metadata = file.path(dirname(root), "results/fit_metadata.json"))
sha256 <- function(path) digest::digest(file = path, algo = "sha256")
fit_metadata <- fromJSON(paths[["fit_metadata"]])
stopifnot(sha256(paths[["pair_estimates"]]) == fit_metadata$output_sha256[["pair_estimates.csv"]],
          sha256(paths[["member_estimates"]]) == fit_metadata$output_sha256[["member_estimates.csv"]],
          sha256(paths[["panel"]]) == fit_metadata$data_sha256[["panel_individual.dta"]])
variables <- fromJSON(paths[["ml_metadata"]])$clan_variables
stopifnot(length(variables) == 46L, !anyDuplicated(variables))

panel <- as.data.frame(read_dta(paths[["panel"]]))
panel$post <- as.integer(panel$post)
stopifnot(nrow(panel) == 2608L, !anyDuplicated(panel[c("id", "post")]),
          all(table(panel$group_id, panel$post) %in% c(0L, 2L)))
panel$malepair_01 <- as.numeric(panel$male_i == 0 & panel$male_j == 1)
panel$malepair_10 <- as.numeric(panel$male_i == 1 & panel$male_j == 0)
panel$malepair_11 <- as.numeric(panel$male_i == 1 & panel$male_j == 1)
panel$friendship_oneway <- as.numeric(panel$friendship == 1)
panel$friendship_mutual <- as.numeric(panel$friendship == 2)
stopifnot(all(variables %in% names(panel)),
          all(panel$HighCCEI_both_high == as.numeric(panel$ccei_i >= panel$ccei_j)))

# Restore missing survey responses before orienting or averaging the pair.
missing_sources <- setNames(rep("", length(variables)), variables)
for (variable in variables) {
  panel[[variable]] <- as.numeric(panel[[variable]])
  flag <- paste0(variable, "_missing")
  if (flag %in% names(panel)) {
    stopifnot(all(panel[[flag]] %in% 0:1))
    panel[[variable]][panel[[flag]] == 1L] <- NA_real_
    missing_sources[[variable]] <- flag
  }
}

pair <- read.csv(paths[["pair_estimates"]],
                 colClasses = c(group_id = "character", id_i = "character", id_j = "character"))
members <- read.csv(paths[["member_estimates"]],
                    colClasses = c(id = "character", group_id = "character", partner_id = "character"))
pair$post <- as.integer(pair$t)
members$post <- as.integer(members$t)
stopifnot(nrow(pair) == 1304L, !anyDuplicated(pair[c("group_id", "post")]),
          nrow(members) == 2608L, !anyDuplicated(members[c("id", "post")]))
bool <- function(x) {
  text <- tolower(as.character(x))
  stopifnot(all(text %in% c("true", "false")))
  text == "true"
}
flag_names <- c("converged", "phi_conditionally_flat", "exact_equal_precision",
                "phi_lower_bound", "phi_upper_bound")
for (name in flag_names) pair[[name]] <- bool(pair[[name]])
member_bounds <- grep("^(rho|r)_[ij]_(lower|upper)_bound$", names(pair), value = TRUE)
pair$any_member_parameter_bound <- rowSums(sapply(pair[member_bounds], bool)) > 0L
stopifnot(all(pair$converged), sum(is.finite(pair$phi_hat)) == 1244L,
          identical(is.na(pair$phi_hat), pair$phi_conditionally_flat),
          identical(pair$phi_conditionally_flat, pair$exact_equal_precision),
          all(pair$phi_hat[!is.na(pair$phi_hat)] >= 0 & pair$phi_hat[!is.na(pair$phi_hat)] <= 1))
panel <- panel |>
  left_join(select(members, id, post, r_hat), by = c("id", "post"), relationship = "one-to-one")
stopifnot(!anyNA(panel$r_hat))

pair_metadata <- select(pair, group_id, post, phi_hat, all_of(flag_names),
                        any_member_parameter_bound, conditional_phi_loglik_range,
                        projected_gradient_max)
blocks <- split(panel, interaction(panel$group_id, panel$post, drop = TRUE, lex.order = TRUE))
orient <- function(by) {
  features <- bind_rows(lapply(blocks, function(block) {
    stopifnot(nrow(block) == 2L, n_distinct(block$class) == 1L)
    rank <- if (by == "higher_ccei") block$ccei_i else block$r_hat
    chosen <- block[rank == max(rank), , drop = FALSE]
    # Ties are represented symmetrically, rather than by arbitrary member ID.
    values <- vapply(variables, function(v)
      if (anyNA(chosen[[v]])) NA_real_ else mean(chosen[[v]]), numeric(1))
    data.frame(group_id = block$group_id[1], class = block$class[1],
               orientation_tie = nrow(chosen) == 2L, as.list(values), check.names = FALSE)
  }))
  result <- pair_metadata |>
    left_join(features, by = c("group_id", "post"), relationship = "one-to-one") |>
    arrange(group_id, post)
  stopifnot(nrow(result) == 1304L, !anyNA(result$class), !anyNA(result$orientation_tie),
            !anyDuplicated(result[c("group_id", "post")]))
  differences <- grep("_diff$", variables, value = TRUE)
  ties <- as.matrix(result[result$orientation_tie, differences, drop = FALSE])
  stopifnot(all(abs(ties[!is.na(ties)]) < 1e-8))
  result
}
analysis_data <- list(higher_ccei = orient("higher_ccei"),
                      higher_precision = orient("higher_precision"))
stopifnot(sum(analysis_data$higher_ccei$orientation_tie) == 199L,
          sum(analysis_data$higher_ccei$orientation_tie & !is.na(analysis_data$higher_ccei$phi_hat)) == 176L,
          !any(analysis_data$higher_precision$orientation_tie & !is.na(analysis_data$higher_precision$phi_hat)))
saveRDS(analysis_data, file.path(root, "data/analysis_data.rds"))

stem_labels <- c(mathscore = "Math score", outgoing = "Outgoingness", opened = "Openness",
  agreeable = "Agreeableness", conscientious = "Conscientiousness", stable = "Emotional stability",
  height = "Height", inclass_n_friends = "In-class out-degree", inclass_n = "In-class out-degree",
  inclass_popularity = "In-class in-degree", pblclass_horizontal = "Horizontal discussion/PBL",
  teacher_induce = "Teacher encouragement", peer_sociable = "Sociable classmates",
  peer_fair = "Fair classmates", peer_helpful = "Helpful classmates", peer_selfish = "Selfish classmates",
  peer_reciprocal = "Reciprocal classmates", class_sociable = "Classroom sociability",
  class_belonged = "Classroom belonging", class_outcast = "Classroom exclusion", class_harass = "Classroom harassment")
indicator_labels <- c(malepair_01 = "Female focal member with male partner",
  malepair_10 = "Male focal member with female partner", malepair_11 = "Male-male pair",
  friendship_oneway = "One-way friendship", friendship_mutual = "Mutual friendship", post = "Endline")
dictionary <- bind_rows(lapply(variables, function(variable) {
  type <- if (variable == "post") "wave" else if (variable %in% names(indicator_labels)) "indicator" else if (grepl("_diff$", variable)) "difference" else "own"
  label <- if (variable %in% names(indicator_labels)) indicator_labels[[variable]] else {
    stem <- sub("_(i|diff)$", "", variable)
    paste0(stem_labels[[stem]], if (type == "difference") ": focal minus partner" else ": focal member")
  }
  source <- if (grepl("^malepair_", variable)) "male_i; male_j" else if (grepl("^friendship_", variable)) "friendship" else variable
  data.frame(variable, label, type, source_panel_variable = source,
    missing_flag = missing_sources[[variable]],
    tie_rule = "Average both member vectors; require both observed for each feature", stringsAsFactors = FALSE)
}))
stopifnot(!anyNA(dictionary$label), nrow(dictionary) == 46L)
write.csv(dictionary, file.path(root, "data/variable_dictionary.csv"), row.names = FALSE)

summary <- bind_rows(lapply(names(analysis_data), function(orientation) {
  data <- analysis_data[[orientation]]
  valid <- is.finite(data$phi_hat)
  missing <- rowSums(is.na(data[, variables])) > 0L
  data.frame(orientation, pair_waves = nrow(data), pairs = n_distinct(data$group_id),
    reported_phi = sum(valid), missing_phi = sum(!valid), valid_pairs = n_distinct(data$group_id[valid]),
    baseline_reported = sum(valid & data$post == 0L), endline_reported = sum(valid & data$post == 1L),
    lower_bound = sum(data$phi_lower_bound), upper_bound = sum(data$phi_upper_bound),
    interior_reported = sum(valid & !data$phi_lower_bound & !data$phi_upper_bound),
    tied_orientation_all = sum(data$orientation_tie), tied_orientation_reported = sum(data$orientation_tie & valid),
    any_feature_missing_all = sum(missing), any_feature_missing_reported = sum(missing & valid),
    complete_feature_reported = sum(valid & !missing), classes = n_distinct(data$class))
}))
write.csv(summary, file.path(root, "outputs/sample_summary.csv"), row.names = FALSE)
provenance <- list(
  created_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  outcome = "Joint five-parameter maximum-likelihood phi_hat; missing flat slices excluded in model stage",
  inputs = lapply(paths, function(path) list(path = normalizePath(path), sha256 = sha256(path))),
  source_sha256 = sha256(script),
  output_sha256 = lapply(c("data/analysis_data.rds", "data/variable_dictionary.csv", "outputs/sample_summary.csv"),
    function(name) list(path = name, sha256 = sha256(file.path(root, name)))))
write_json(provenance, file.path(root, "outputs/input_provenance.json"), pretty = TRUE, auto_unbox = TRUE)
writeLines(capture.output(sessionInfo()), file.path(root, "logs/prepare_session.txt"))
print(summary)
cat("Prepared two orientations, each with 1,304 pair-waves and 46 features.\n")
