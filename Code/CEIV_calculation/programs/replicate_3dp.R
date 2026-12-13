# Calculate the October fresh CEIV target from choices. The estimator and
# per-case search below use the archived run's calibration and stopping rule.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) stop('Expected package directory, temporary output directory and worker count')
root <- normalizePath(args[1L], mustWork = TRUE)
out <- normalizePath(args[2L], mustWork = TRUE)
workers <- as.integer(args[3L])
if (is.na(workers) || workers < 1L) stop('Workers must be a positive integer')
source(file.path(root, 'programs', 'collective_indices.R'))
source(file.path(root, 'programs', 'ceiv_search.R'))
z3 <- Sys.getenv('Z3_BINARY', unname(Sys.which('z3')))
if (!nzchar(z3) || file.access(z3, 1) != 0L) stop('Set Z3_BINARY to an executable Z3 binary')
z3 <- normalizePath(z3, mustWork = TRUE)
tolerance <- 1e-4
seconds <- 15
message('Building 1,304 cases from individual and joint choices...')
cases <- load_cases(file.path(root, 'input'), Q('1/1000000'))
stopifnot(length(cases) == 1304L)
message(sprintf('Solving all %d pair-waves with %d worker(s)...', length(cases), workers))

one_case <- function(cs) {
  row <- solve_ceiv(cs, z3, seconds, tolerance)
  row$eta1_status <- NULL
  row
}

# Batches provide progress while preserving the original row order.
# On Windows, use one worker because fork workers are unavailable.
if (.Platform$OS.type == 'windows') workers <- 1L
batch_size <- max(64L, 8L * workers)
indices <- seq_along(cases)
blocks <- split(indices, ceiling(indices / batch_size))
results <- vector('list', length(blocks))
for (i in seq_along(blocks)) {
  idx <- blocks[[i]]
  result <- parallel::mclapply(cases[idx], one_case, mc.cores = workers, mc.preschedule = FALSE)
  if (any(!vapply(result, is.data.frame, logical(1)))) stop('One or more solver workers failed')
  results[[i]] <- do.call(rbind, result)
  message(sprintf('Completed %d / %d', max(idx), length(cases)))
}
df <- do.call(rbind, results)
row.names(df) <- NULL
if (anyNA(df[, c('CEIV_lower', 'CEIV_upper', 'CEIV', 'attained_at_1')]) ||
    any(nzchar(df$flag)) || any(df$CEIV_upper - df$CEIV_lower > tolerance) ||
    any(df$CEIV_lower < 0 | df$CEIV_lower > df$CEIV_upper | df$CEIV_upper > 1) ||
    any(df$attained_at_1 != (df$CEIV_lower == 1 & df$CEIV_upper == 1)) ||
    any(!is.na(df$upper_engine2[df$attained_at_1])) ||
    !all(df$upper_engine2[!df$attained_at_1] %in% 'unsat')) {
  stop('The solver returned incomplete or inconsistent results')
}
write.csv(df, file.path(out, 'ceiv_fresh.csv'), row.names = FALSE)
disp <- data.frame(group_wave_id = df$group_wave_id, CEIV = sprintf('%.3f', df$CEIV),
  attained_at_1 = df$attained_at_1, upper_engine2 = df$upper_engine2,
  seconds = round(df$seconds, 2), flag = df$flag)
write.csv(disp, file.path(out, 'ceiv_fresh_3dp.csv'), row.names = FALSE)
