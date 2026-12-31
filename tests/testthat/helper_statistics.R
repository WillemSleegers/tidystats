# Helpers to find groups and statistics by name in the output of tidy_stats()

find_group <- function(x, name) {
  names <- vapply(x$groups, function(group) group$name, character(1))
  x$groups[[match(name, names)]]
}

find_value <- function(x, name) {
  names <- vapply(x$statistics, function(stat) stat$name, character(1))
  if (!name %in% names) {
    return(NULL)
  }
  as.numeric(x$statistics[[match(name, names)]]$value)
}

group_names_of <- function(x) {
  vapply(x$groups, function(group) group$name, character(1))
}

# Check a group of correlations against a correlation matrix. Each pair of the
# matrix should be in there exactly once.
expect_correlations <- function(x, m) {
  expect_gt(nrow(m), 1)
  expect_length(x$groups, nrow(m) * (nrow(m) - 1) / 2)

  pairs <- vapply(x$groups, function(group) {
    pair <- c(group$names[[1]]$name, group$names[[2]]$name)
    expect_equal(find_value(group, "correlation"), m[pair[1], pair[2]])
    paste(sort(pair), collapse = " ")
  }, character(1))

  expect_false(anyDuplicated(pairs) > 0)
}

# Check the random effects of lme4 and lmerTest models
expect_lmer_random_effects <- function(x, model) {
  vc <- lme4::VarCorr(model)
  ngrps <- lme4::ngrps(model)
  RE <- find_group(x, "Random effects")

  expect_gt(length(vc), 0)
  expect_equal(group_names_of(RE), c(names(vc), "Residual"))

  for (name in names(vc)) {
    group <- find_group(RE, name)
    SDs <- attr(vc[[name]], "stddev")
    variances <- find_group(group, "Variances")

    if (name %in% names(ngrps)) {
      expect_equal(find_value(group, "N"), ngrps[[name]])
    }

    expect_equal(group_names_of(variances), names(SDs))
    for (i in seq_along(SDs)) {
      variance <- variances$groups[[i]]
      expect_equal(find_value(variance, "standard deviation"), SDs[[i]])
      expect_equal(find_value(variance, "variance"), SDs[[i]]^2)
    }

    if (length(SDs) > 1) {
      expect_correlations(
        find_group(group, "Correlations"), attr(vc[[name]], "correlation")
      )
    }
  }

  residual <- find_group(RE, "Residual")
  expect_equal(find_value(residual, "standard deviation"), sigma(model))
}
