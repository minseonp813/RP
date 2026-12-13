# Same-wave CEIV donors: keep recipients' individual choices and calibration,
# and transplant the donor's complete collective choice/budget block.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 4L) stop('Expected package directory, output directory, workers and pilot cell count')
root <- normalizePath(args[1L], mustWork = TRUE)
dir.create(args[2L], recursive = TRUE, showWarnings = FALSE)
out <- normalizePath(args[2L], mustWork = TRUE)
workers <- as.integer(args[3L]); pilot <- as.integer(args[4L])
stopifnot(!is.na(workers), workers > 0L, !is.na(pilot), pilot >= 0L)
if (.Platform$OS.type == 'windows') workers <- 1L
source(file.path(root, 'programs', 'collective_indices.R'))
source(file.path(root, 'programs', 'ceiv_search.R'))
z3 <- Sys.getenv('Z3_BINARY', unname(Sys.which('z3')))
if (!nzchar(z3) || file.access(z3, 1) != 0L) stop('Set Z3_BINARY to an executable Z3 binary')
z3 <- normalizePath(z3, mustWork = TRUE)
seconds <- 15; tolerance <- 1e-4; epsilon <- '1/1000000'; seed <- 20261211L
started <- proc.time()[3L]

# An expensive cache is reusable only under the same inputs and solver code.
files <- c(file.path(root, 'input', 'data', c('panel_group.dta', 'panel_final.dta',
  'panel_individual.dta', 'base_raw.dta', 'end_raw.dta')),
  file.path(root, 'programs', c('collective_indices.R', 'ceiv_search.R', 'placebo_ceiv.R')), z3)
fingerprint <- list(version = 2L, md5 = tools::md5sum(files), seconds = seconds,
  tolerance = tolerance, epsilon = epsilon, seed = seed, pilot = pilot, use_bound = TRUE,
  arithmetic = Sys.getenv('COLLECTIVE_ARITH_SOLVER', '6'),
  packages = vapply(c('haven', 'gmp', 'jsonlite'), function(p) as.character(packageVersion(p)), character(1)))
config <- file.path(out, 'ceiv_placebo_config.rds')
if (file.exists(config)) {
  if (!identical(readRDS(config), fingerprint)) stop('Placebo cache fingerprint differs; choose a new output directory')
} else {
  if (length(list.files(out, pattern = '^ceiv_placebo_|^donor_checkpoints$'))) stop('Existing placebo results lack a matching fingerprint')
  atomic_write(config, function(p) saveRDS(fingerprint, p))
}
checkpoint_dir <- file.path(out, 'donor_checkpoints')
dir.create(checkpoint_dir, showWarnings = FALSE)
message('Loading frozen individual choices, calibration and collective budgets...')
cases <- load_cases(file.path(root, 'input'), Q(epsilon))
roster <- do.call(rbind, lapply(cases, function(cs) cs$meta[c('group_id', 'post', 'group_wave_id')]))
stopifnot(nrow(roster) == 1304L, !anyDuplicated(roster$group_wave_id),
  identical(as.integer(table(roster$post)), c(652L, 652L)))
donor_sets <- lapply(seq_along(cases), function(i) which(roster$post == roster$post[i] & seq_along(cases) != i))
stopifnot(all(lengths(donor_sets) == 651L))
if (pilot > 0L) {
  set.seed(seed)
  sampled <- sample.int(1304L * 651L, min(pilot, 1304L * 651L), replace = FALSE)
  selected <- split((sampled - 1L) %% 651L + 1L, (sampled - 1L) %/% 651L + 1L)
  for (i in seq_along(donor_sets)) donor_sets[[i]] <- donor_sets[[i]][selected[[as.character(i)]]]
}
targets <- which(lengths(donor_sets) > 0L)
prefix <- if (pilot > 0L) 'ceiv_placebo_pilot' else 'ceiv_placebo'

resolved <- function(x) {
  ok <- !is.na(x$flag) & x$flag == '' & x$eta1_status %in% c('sat', 'unsat') &
    x$eta1_method %in% c('z3', 'join_bound') &
    is.finite(x$CEIV_lower) & is.finite(x$CEIV_upper) & is.finite(x$CEIV) &
    x$CEIV_lower >= 0 & x$CEIV_lower <= x$CEIV & x$CEIV <= x$CEIV_upper &
    x$CEIV_upper <= 1 & x$CEIV_upper - x$CEIV_lower <= tolerance + 1e-12 &
    !is.na(x$attained_at_1) & x$attained_at_1 == (x$eta1_status == 'sat') &
    x$attained_at_1 == (x$CEIV_lower == 1 & x$CEIV_upper == 1) &
    (x$attained_at_1 | (!is.na(x$upper_engine2) & x$upper_engine2 == 'unsat'))
  ok[is.na(ok)] <- FALSE
  ok
}
solve_saved <- function(cs) {
  start <- proc.time()[3L]
  tryCatch(solve_ceiv(cs, z3, seconds = seconds, tolerance = tolerance, use_bound = TRUE), error = function(e)
    data.frame(group_wave_id = cs$meta$group_wave_id, CEIV_lower = NA_real_,
      CEIV_upper = NA_real_, CEIV = NA_real_, attained_at_1 = NA,
      upper_engine2 = NA_character_, calls = NA_integer_, seconds = unname(proc.time()[3L] - start),
      flag = paste('error:', conditionMessage(e)), eta1_status = 'error',
      solver_calls = NA_integer_, eta1_method = NA_character_, join_upper_exact = NA_character_,
      join_group_round = NA_integer_, join_i_round = NA_integer_, join_j_round = NA_integer_,
      stringsAsFactors = FALSE))
}

# The pilot includes actual controls, especially the two values rounded to 1
# whose direct eta=1 tests fail. Own rows never enter the donor matrix.
if (pilot > 0L) {
  reference <- read.csv(file.path(root, 'reference', 'ceiv_fresh.csv'), stringsAsFactors = FALSE)
  rounded_failures <- which(round(reference$CEIV, 3L) == 1 & !reference$attained_at_1)
  stopifnot(length(rounded_failures) == 2L)
  control_rows <- unique(c(rounded_failures, which.min(reference$CEIV), which(reference$attained_at_1)[1L]))
  controls <- lapply(control_rows, function(k) {
    i <- match(reference$group_wave_id[k], roster$group_wave_id)
    stopifnot(!is.na(i))
    got <- solve_saved(cases[[i]])
    fields <- c('CEIV_lower', 'CEIV_upper', 'CEIV', 'attained_at_1')
    stopifnot(resolved(got), all(unlist(got[fields]) == unlist(reference[k, fields])))
    message('Pilot own control verified: ', roster$group_wave_id[i])
    got
  })
  atomic_write(file.path(out, 'ceiv_placebo_pilot_own_controls.csv'),
    function(p) write.csv(do.call(rbind, controls), p, row.names = FALSE))
}

id_classes <- c(group_id = 'character', group_wave_id = 'character', donor_group_id = 'character',
  donor_group_wave_id = 'character', upper_engine2 = 'character', flag = 'character', eta1_status = 'character',
  eta1_method = 'character', join_upper_exact = 'character', solver_calls = 'integer',
  join_group_round = 'integer', join_i_round = 'integer', join_j_round = 'integer')
read_checkpoint <- function(path) read.csv(path, colClasses = id_classes, stringsAsFactors = FALSE)
run_target <- function(i) {
  donors <- donor_sets[[i]]
  path <- file.path(checkpoint_dir, paste0(roster$group_wave_id[i], '.csv'))
  rows <- if (file.exists(path)) read_checkpoint(path) else NULL
  if (!is.null(rows)) {
    stopifnot(!anyDuplicated(rows$donor_group_id), all(rows$group_wave_id == roster$group_wave_id[i]),
      all(rows$group_id == roster$group_id[i]), all(rows$post == roster$post[i]),
      all(rows$donor_post == roster$post[i]), all(rows$donor_group_id %in% roster$group_id[donors]),
      all(rows$donor_group_wave_id == paste(rows$donor_group_id, rows$donor_post, sep = '_')))
  }
  completed <- if (is.null(rows)) character() else rows$donor_group_id[resolved(rows)]
  pending <- donors[!roster$group_id[donors] %in% completed]
  for (k in seq_along(pending)) {
    j <- pending[k]
    cs <- cases[[i]]
    cs$group <- cases[[j]]$group
    cs$meta$ccei_group <- cases[[j]]$meta$ccei_group
    value <- solve_saved(cs)
    previous <- if (is.null(rows)) NULL else rows[rows$donor_group_id == roster$group_id[j], ]
    retry <- !is.null(previous) && nrow(previous) > 0L
    attempts <- if (retry) previous$attempts + 1L else 1L
    elapsed <- if (retry) previous$total_seconds + value$seconds else value$seconds
    row <- cbind(roster[i, ], donor_group_id = roster$group_id[j], donor_post = roster$post[j],
      donor_group_wave_id = roster$group_wave_id[j], value[setdiff(names(value), 'group_wave_id')],
      attempts = attempts, total_seconds = elapsed)
    if (!is.null(rows)) rows <- rows[rows$donor_group_id != roster$group_id[j], ]
    rows <- rbind(rows, row)
    if (k %% 16L == 0L || k == length(pending)) {
      rows <- rows[order(match(rows$donor_group_id, roster$group_id[donors])), ]
      atomic_write(path, function(p) write.csv(rows, p, row.names = FALSE))
      message(sprintf('%s: saved %d/%d donors, %d resolved', roster$group_wave_id[i],
        nrow(rows), length(donors), sum(resolved(rows))))
    }
  }
  path
}
message(sprintf('%s: %d donor cells, %d target pair-waves, %d workers',
  if (pilot > 0L) 'Pilot' else 'Full benchmark', sum(lengths(donor_sets)), length(targets), workers))
paths <- parallel::mclapply(targets, run_target, mc.cores = workers, mc.preschedule = FALSE)
if (any(!vapply(paths, function(p) is.character(p) && length(p) == 1L &&
    !inherits(p, 'try-error'), logical(1)))) stop('A target worker failed; completed checkpoints are preserved')
donors <- do.call(rbind, lapply(paths, read_checkpoint))
donors <- donors[order(donors$post, donors$group_id, donors$donor_group_id), ]
stopifnot(nrow(donors) == sum(lengths(donor_sets)),
  !anyDuplicated(donors[c('group_id', 'post', 'donor_group_id')]),
  all(donors$group_id != donors$donor_group_id), all(donors$post == donors$donor_post))
atomic_write(file.path(out, paste0(prefix, '_donors.csv')),
  function(p) write.csv(donors, p, row.names = FALSE))

summaries <- lapply(targets, function(i) {
  x <- donors[donors$group_wave_id == roster$group_wave_id[i], ]
  if (nrow(x) != length(donor_sets[[i]]) || !all(resolved(x))) return(NULL)
  cbind(roster[i, ], n_donors = nrow(x), ceiv_placebo_mean = mean(x$CEIV),
    ceiv_placebo_mean_lower = mean(x$CEIV_lower), ceiv_placebo_mean_upper = mean(x$CEIV_upper),
    ceiv1_placebo_share = mean(x$eta1_status == 'sat'),
    seconds_per_cell_mean = mean(x$seconds), seconds_total = sum(x$total_seconds))
})
summary <- do.call(rbind, summaries)
if (is.null(summary)) summary <- data.frame(group_id = character(), post = integer(),
  group_wave_id = character(), n_donors = integer(), ceiv_placebo_mean = numeric(),
  ceiv_placebo_mean_lower = numeric(), ceiv_placebo_mean_upper = numeric(),
  ceiv1_placebo_share = numeric(), seconds_per_cell_mean = numeric(), seconds_total = numeric())
if (pilot > 0L) summary$pilot_only <- rep(TRUE, nrow(summary))
summary_name <- if (pilot > 0L) 'ceiv_placebo_pilot_summary.csv' else 'ceiv_placebo_mean.csv'
atomic_write(file.path(out, summary_name), function(p) write.csv(summary, p, row.names = FALSE))
timing <- data.frame(pilot_only = pilot > 0L, seed = seed, requested_cells = nrow(donors),
  resolved_cells = sum(resolved(donors)), flagged_cells = sum(!resolved(donors)),
  completed_targets = nrow(summary), requested_targets = length(targets), workers = workers,
  seconds_per_cell_mean = mean(donors$seconds), seconds_per_cell_median = median(donors$seconds),
  seconds_per_cell_p95 = unname(quantile(donors$seconds, .95)),
  summed_solver_seconds = sum(donors$total_seconds), wall_seconds_this_run = unname(proc.time()[3L] - started))
atomic_write(file.path(out, paste0(prefix, '_timing.csv')),
  function(p) write.csv(timing, p, row.names = FALSE))
print(timing)
if (any(!resolved(donors))) stop('Unresolved donor cells saved; rerun to retry flagged cells. Incomplete targets were not averaged')
if (pilot == 0L) stopifnot(nrow(summary) == 1304L, all(summary$n_donors == 651L))
