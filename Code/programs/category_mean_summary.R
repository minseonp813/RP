# Simple category means with normal SD/sqrt(n) intervals.
category_mean_summary <- function(data, value, category, reference) {
  groups <- levels(data[[category]])
  data[[category]] <- relevel(data[[category]], ref = reference)
  X <- model.matrix(reformulate(category), data)
  fit <- fixest::feols(reformulate(category, response = value),
    data = data, vcov = ~class,
    ssc = fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE, t.df = "min"))
  stopifnot(nobs(fit) == nrow(data), identical(colnames(X), names(coef(fit))))
  category_X <- X[match(groups, as.character(data[[category]])), , drop = FALSE]
  rownames(category_X) <- groups
  G <- length(unique(data$class))
  stats <- data.frame(category = factor(groups, levels = groups),
    mean = unname(tapply(data[[value]], data[[category]], mean)[groups]),
    sd = unname(tapply(data[[value]], data[[category]], sd)[groups]),
    n = as.integer(table(data[[category]])[groups]), clusters = G, df = G - 1L)
  stats$se <- stats$sd / sqrt(stats$n)
  stats$low <- stats$mean - qnorm(.975) * stats$se
  stats$high <- stats$mean + qnorm(.975) * stats$se
  stats$mean_inference <- "Simple category means; normal CI using SD/sqrt(n)"
  list(fit = fit, stats = stats, category_X = category_X)
}
