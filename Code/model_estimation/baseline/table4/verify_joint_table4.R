#!/usr/bin/env Rscript
# Independent fixed-effect check; does not update manuscript assets.
suppressPackageStartupMessages({library(haven); library(dplyr); library(fixest)})
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
root <- dirname(normalizePath(script))
code <- dirname(dirname(dirname(root)))
panel <- as.data.frame(read_dta(file.path(code, "data/panel_individual.dta")))
members <- read.csv(file.path(dirname(root), "results/member_estimates.csv"),
                    colClasses = c(id = "character", group_id = "character", partner_id = "character"))
panel$id <- as.character(panel$id)
panel$partner_id <- as.character(panel$partner_id)
panel$t <- as.numeric(panel$post)
members <- select(members, id, t, r_hat)
d <- panel |>
  left_join(members, by = c("id", "t"), relationship = "one-to-one") |>
  left_join(rename(members, partner_id = id, r_hat_j = r_hat),
            by = c("partner_id", "t"), relationship = "many-to-one")
stopifnot(nrow(d) == 2608L, !anyNA(d$r_hat), !anyNA(d$r_hat_j))
d$higher_r <- as.numeric(d$r_hat >= d$r_hat_j)
d$log_ratio_r <- log(d$r_hat / d$r_hat_j)
ratio_sd <- sd(d$log_ratio_r)
d$log_ratio_r_sd <- d$log_ratio_r / ratio_sd
ties_all <- sum(d$r_hat == d$r_hat_j)
d <- d[!is.na(d$I_ccei) & !is.na(d$M_ccei), ]
stopifnot(nrow(d) == 2560L, n_distinct(d$class) == 64L)

group <- strsplit("mathscore_i mathscore_diff height_i height_diff outgoing_i outgoing_diff opened_i opened_diff agreeable_i agreeable_diff conscientious_i conscientious_diff stable_i stable_diff female_i_male_j male_i_female_j", " ")[[1]]
group_nog <- setdiff(group, c("female_i_male_j", "male_i_female_j"))
friend <- strsplit("inclass_n_friends_i inclass_n_diff inclass_popularity_i inclass_pop_diff", " ")[[1]]
missing <- strsplit("mathscore_diff_missing outgoing_diff_missing opened_diff_missing agreeable_diff_missing conscientious_diff_missing stable_diff_missing", " ")[[1]]
share <- strsplit("corner_share_i corner_share_diff mid_share_i mid_share_diff", " ")[[1]]
for (v in c(group, friend, missing, share)) d[[v]][is.na(d[[v]])] <- 0

rows <- list()
column <- 0L
for (x in c("higher_r", "log_ratio_r_sd")) {
  for (spec in 1:3) {
    column <- column + 1L
    controls <- if (spec == 1L) character() else c(if (spec == 3L) group_nog else group, friend, missing, share)
    rhs <- c(x, "M_ccei", controls)
    fe <- if (spec == 3L) "id" else "class"
    formula <- as.formula(paste("I_ccei ~", paste(rhs, collapse = "+"), "|", fe))
    fit <- feols(formula, data = d, fixef.rm = "none", vcov = ~class,
                 ssc = ssc(K.adj = FALSE, G.adj = FALSE), notes = FALSE)
    within_x <- as.matrix(d[rhs])
    for (j in seq_along(rhs)) within_x[, j] <- within_x[, j] - ave(within_x[, j], d[[fe]], FUN = mean)
    k_python <- sum(apply(within_x, 2, sd) > 1e-12)
    correction <- 64 / 63 * (nrow(d) - 1) / (nrow(d) - k_python)
    within_y <- d$I_ccei - ave(d$I_ccei, d[[fe]], FUN = mean)
    rows[[column]] <- data.frame(col = column, x, b = coef(fit)[[x]],
      se_python_correction = se(fit)[[x]] * sqrt(correction),
      M_b = coef(fit)[["M_ccei"]],
      M_se_python_correction = se(fit)[["M_ccei"]] * sqrt(correction),
      n = nobs(fit), clusters = n_distinct(d$class),
      r2 = 1 - sum(resid(fit)^2) / sum((d$I_ccei - mean(d$I_ccei))^2),
      r2_within = 1 - sum(resid(fit)^2) / sum(within_y^2),
      k_python)
  }
}
results <- bind_rows(rows)
write.csv(results, file.path(root, "independent_r_check.csv"), row.names = FALSE)
write.csv(data.frame(member_waves_all = nrow(panel), member_waves_regression = nrow(d),
  precision_tie_member_waves_all = ties_all,
  precision_tie_member_waves_regression = sum(d$r_hat == d$r_hat_j),
  log_ratio_sd_all = ratio_sd, clusters = n_distinct(d$class)),
  file.path(root, "sample_check.csv"), row.names = FALSE)
print(results, digits = 12)
cat("All-member log precision ratio SD:", format(ratio_sd, digits = 16), "\n")
cat("Exact precision tie member-waves, all/regression:", ties_all,
    sum(d$r_hat == d$r_hat_j), "\n")
