# A strictly affordable individual bundle is strictly preferred to the group
# choice. Their coordinatewise join therefore certifies failure at its cost.
ceiv_join_upper <- function(cs) {
  T <- nrow(cs$group)
  strict <- lapply(1:2, function(m) base::matrix(
    as.logical(costs(cs$ind[[m]], cs$group) < cs$e[[m]]), nrow(cs$ind[[m]]), T))
  best <- list(bound = Q(1), group_round = NA_integer_, i_round = NA_integer_, j_round = NA_integer_)
  for (t in seq_len(T)) {
    a <- which(strict[[1]][, t]); b <- which(strict[[2]][, t])
    if (!length(a) || !length(b)) next
    xx <- outer(cs$ind[[1]]$x[a], cs$ind[[2]]$x[b], pmax)
    yy <- outer(cs$ind[[1]]$y[a], cs$ind[[2]]$y[b], pmax)
    g <- cs$group[t, ]; num <- xx*g$iy + yy*g$ix
    own <- g$x*g$iy + g$y*g$ix
    stopifnot(all(num == round(num)), all(num < 2^53), own == round(own), own > 0, own < 2^53)
    k <- which.min(num); bound <- Q(num[k], own)
    if (bound < best$bound || (bound == best$bound && is.na(best$group_round))) {
      best <- list(bound = bound, group_round = as.integer(18L + t),
        i_round = a[(k-1L) %% length(a) + 1L], j_round = b[(k-1L) %/% length(a) + 1L])
    }
  }
  best
}

# Default actual-pair replication retains the October bisection sequence.
# Donors may use a proved upper bound while retaining the same dyadic grid.
solve_ceiv <- function(cs, z3, seconds = 15, tolerance = 1e-4, use_bound = FALSE) {
  solver_calls <- 0L
  test_eta <- function(model, eta, arith = '6', long = FALSE) {
    old <- Sys.getenv('COLLECTIVE_ARITH_SOLVER', '6')
    Sys.setenv(COLLECTIVE_ARITH_SOLVER = arith)
    on.exit(Sys.setenv(COLLECTIVE_ARITH_SOLVER = old))
    solver_calls <<- solver_calls + 1L
    r <- varying_test(model, eta, z3, if (long) 10 * seconds else seconds)
    if (r$status == 'unknown' && !long) r <- test_eta(model, eta, arith, long = TRUE)
    r
  }

  id <- cs$meta$group_wave_id; start <- proc.time()[3]
  model <- varying_model(cs); log <- list()
  rec <- function(eta, r) log[[length(log) + 1L]] <<- data.frame(eta = eta, status = r$status, seconds = r$seconds)
  check <- function(eta) {
    r <- test_eta(model, eta); rec(eta, r)
    if (r$status == 'sat') witness <<- list(eta = eta, value = as.character(r$value))
    r$status
  }
  witness <- NULL; lo <- 0; hi <- 1; flag <- ''
  certificate <- if (use_bound) ceiv_join_upper(cs) else NULL
  certified <- use_bound && !is.na(certificate$group_round)
  if (certified) {
    r1 <- list(status = 'unsat')
    M <- 2^ceiling(log2(1/tolerance))
    stopifnot(is.finite(M), M <= 2^53)
    numerator <- gmp::numerator(certificate$bound); denominator <- gmp::denominator(certificate$bound)
    H <- as.numeric((numerator*gmp::as.bigz(M) + denominator-1L) %/% denominator)
    L <- 0
    probe <- function(k) {
      status <- check(k/M)
      if (status == 'sat') L <<- k else if (status == 'unsat') H <<- k
      else flag <<- 'unknown_in_bisection'
    }
    if (H > 1) probe(H-1)
    while (H-L > 1 && !nzchar(flag)) probe(floor((L+H)/2))
    lo <- L/M; hi <- H/M
  } else {
    r1 <- test_eta(model, 1); rec(1, r1)
    if (r1$status == 'sat') { lo <- 1; hi <- 1; witness <- list(eta = 1, value = as.character(r1$value)) }
    else if (r1$status == 'unknown') flag <- 'eta1_unknown'
    if (lo < 1) {
      while (hi-lo > tolerance) {
        mid <- (lo+hi)/2; status <- check(mid)
        if (status == 'sat') lo <- mid else if (status == 'unsat') hi <- mid
        else { flag <- paste(flag, 'unknown_in_bisection'); break }
      }
    }
  }
  L <- if (length(log)) do.call(rbind, log) else data.frame(eta = numeric(), status = character())
  if (any(L$status == 'sat') && any(L$status == 'unsat') && max(L$eta[L$status == 'sat']) >= min(L$eta[L$status == 'unsat'])) flag <- paste(flag, 'non_monotone')
  if (lo > hi) flag <- paste(flag, 'lo_gt_hi')
  if (lo > 0 && (is.null(witness) || witness$eta != lo)) flag <- paste(flag, 'lower_without_witness')
  cross <- NA_character_
  if (hi < 1 || (use_bound && r1$status == 'unsat')) {
    rc <- test_eta(model, hi, arith = '2'); cross <- rc$status
    if (rc$status == 'sat') flag <- paste(flag, 'engine2_refutes_upper')
    else if (rc$status == 'unknown') flag <- paste(flag, 'engine2_unknown')
  }
  if (hi == 1 && lo < 1 && !(use_bound && r1$status == 'unsat')) flag <- paste(flag, 'upper_is_one_without_attainment')
  row <- data.frame(group_wave_id = id, CEIV_lower = lo, CEIV_upper = hi, CEIV = (lo+hi)/2,
    attained_at_1 = if (r1$status == 'unknown') NA else r1$status == 'sat', upper_engine2 = cross,
    calls = length(log), seconds = unname(proc.time()[3]-start), flag = trimws(flag),
    eta1_status = r1$status, stringsAsFactors = FALSE)
  if (use_bound) {
    row$solver_calls <- solver_calls
    row$eta1_method <- if (certified) 'join_bound' else 'z3'
    row$join_upper_exact <- if (certified) qtext(certificate$bound) else NA_character_
    row$join_group_round <- certificate$group_round
    row$join_i_round <- certificate$i_round
    row$join_j_round <- certificate$j_round
  }
  row
}
