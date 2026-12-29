# Compare against the values returned by lavaan's own public functions rather
# than hard-coded constants, so the tests verify tidy_stats's extraction
# independent of the lavaan version.

# Helpers -----------------------------------------------------------------

HS_model <- "
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
"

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

# Check the statistics of each parameter against a parameter table
expect_estimates <- function(x, name, pe) {
  groups <- find_group(x, name)$groups
  expect_gt(nrow(pe), 0)
  expect_length(groups, nrow(pe))

  for (i in seq_len(nrow(pe))) {
    expect_true(startsWith(groups[[i]]$name, pe$lhs[i]))
    expect_equal(find_value(groups[[i]], "estimate"), pe$est[i])
    expect_equal(find_value(groups[[i]], "standard error"), pe$se[i])
    if (!is.na(pe$z[i])) {
      expect_equal(find_value(groups[[i]], "statistic"), pe$z[i])
      expect_equal(find_value(groups[[i]], "p"), pe$pvalue[i])
    }
    expect_equal(
      find_value(groups[[i]], "standardized estimate (all)"), pe$std.all[i]
    )
  }
}

expect_model_test <- function(x, model) {
  group <- find_group(x, "Model Test User Model")
  test <- lavaan::lavInspect(model, "test")$standard

  expect_equal(find_value(group, "k"), lavaan::lavInspect(model, "npar"))
  expect_equal(
    find_value(group, "observations"), lavaan::lavInspect(model, "ntotal")
  )
  expect_equal(find_value(group, "statistic"), test$stat)
  expect_equal(find_value(group, "df"), test$df)
}

# cfa() -------------------------------------------------------------------

test_that("lavaan cfa works", {
  skip_if_not_installed("lavaan", "0.6-17")

  model <- lavaan::cfa(HS_model, data = lavaan::HolzingerSwineford1939)
  result <- tidy_stats(model)
  pe <- lavaan::parameterEstimates(model, standardized = TRUE)
  fit <- lavaan::fitMeasures(model)

  expect_equal(result$method, "Confirmatory factor analysis")
  expect_equal(result$estimator, "ML")
  expect_model_test(result, model)

  fit_group <- find_group(result, "Fit measures")
  expect_equal(find_value(fit_group, "Comparative fit index"), fit[["cfi"]])
  expect_equal(
    find_value(fit_group, "Loglikelihood user model"), fit[["logl"]]
  )
  expect_equal(
    find_value(fit_group, "Akaike information criterion"), fit[["aic"]]
  )
  expect_equal(
    find_value(fit_group, "Root mean square error of approximation"),
    fit[["rmsea"]]
  )

  expect_estimates(result, "Latent variables", pe[pe$op == "=~", ])
  expect_estimates(
    result, "Covariances", pe[pe$op == "~~" & pe$lhs != pe$rhs, ]
  )
  expect_estimates(
    result, "Variances", pe[pe$op == "~~" & pe$lhs == pe$rhs, ]
  )
})

test_that("lavaan args work", {
  skip_if_not_installed("lavaan", "0.6-17")

  model <- lavaan::cfa(HS_model, data = lavaan::HolzingerSwineford1939)
  result <- tidy_stats(
    model,
    args = list(fit.measures = FALSE, standardized = FALSE)
  )

  names <- vapply(result$groups, function(group) group$name, character(1))
  expect_false("Fit measures" %in% names)

  loading <- find_group(result, "Latent variables")$groups[[2]]
  expect_null(find_value(loading, "standardized estimate (all)"))
})

test_that("lavaan multigroup with equality constraints works", {
  skip_if_not_installed("lavaan", "0.6-17")

  model <- lavaan::cfa(
    HS_model,
    data = lavaan::HolzingerSwineford1939,
    group = "school", group.equal = "loadings"
  )
  result <- tidy_stats(model)
  pe <- lavaan::parameterEstimates(
    model,
    standardized = TRUE, remove.unused = TRUE
  )
  expect_model_test(result, model)

  groups <- find_group(result, "Groups")$groups
  labels <- lavaan::lavInspect(model, "group.label")
  nobs <- lavaan::lavInspect(model, "nobs")
  stats <- lavaan::lavInspect(model, "test")$standard$stat.group
  expect_length(groups, 2)

  for (g in 1:2) {
    group_pe <- pe[pe$group == g, ]
    model_test <- find_group(groups[[g]], "Model Test User Model")

    expect_equal(groups[[g]]$name, labels[g])
    expect_equal(find_value(model_test, "n"), nobs[g])
    expect_equal(find_value(model_test, "statistic"), stats[g])
    expect_estimates(
      groups[[g]], "Latent variables", group_pe[group_pe$op == "=~", ]
    )
    # Includes only the intercepts that lavaan's summary() shows
    expect_estimates(
      groups[[g]], "Intercepts", group_pe[group_pe$op == "~1", ]
    )
  }
})

test_that("lavaan group labels in the model syntax work", {
  skip_if_not_installed("lavaan", "0.6-17")

  data <- lavaan::HolzingerSwineford1939
  data$group <- ifelse(data$school == "Pasteur", "A", "B")
  model <- lavaan::cfa(
    "visual =~ x1 + x2 + x3",
    data = data, group = "group"
  )
  expected <- find_group(tidy_stats(model), "Groups")

  # lavaan matches the groups by position, so the order of the labels in the
  # syntax should not matter
  for (labels in list(c("A", "B"), c("B", "A"), 1:2)) {
    syntax <- paste0("group: ", labels, "\nvisual =~ x1 + x2 + x3\n")
    model_labels <- lavaan::cfa(
      paste(syntax, collapse = ""),
      data = data, group = "group", meanstructure = TRUE
    )
    result <- find_group(tidy_stats(model_labels), "Groups")
    expect_equal(result, expected, tolerance = 1e-5)
  }
})

test_that("lavaan efa blocks work", {
  skip_if_not_installed("lavaan", "0.6-17")

  set.seed(1)
  model <- lavaan::cfa(
    'efa("efa")*f1 + efa("efa")*f2 =~ x1 + x2 + x3 + x4 + x5 + x6',
    data = lavaan::HolzingerSwineford1939
  )
  result <- tidy_stats(model)
  pe <- lavaan::parameterEstimates(model, standardized = TRUE)

  expect_model_test(result, model)
  expect_estimates(result, "Latent variables", pe[pe$op == "=~", ])
})

test_that("lavaan ordered data works", {
  skip_if_not_installed("lavaan", "0.6-17")

  items <- paste0("x", 1:6)
  data <- lavaan::HolzingerSwineford1939
  data[items] <- lapply(data[items], function(x) {
    cut(x, quantile(x, c(0, .3, .7, 1)), include.lowest = TRUE, labels = FALSE)
  })
  model <- lavaan::cfa(
    "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6",
    data = data, ordered = TRUE
  )
  result <- tidy_stats(model)
  pe <- lavaan::parameterEstimates(model, standardized = TRUE)

  expect_equal(result$estimator, "DWLS")
  expect_model_test(result, model)
  expect_estimates(result, "Latent variables", pe[pe$op == "=~", ])

  # There is no log-likelihood, so also no information criteria
  fit_group <- find_group(result, "Fit measures")
  expect_equal(
    find_value(fit_group, "Comparative fit index"),
    lavaan::fitMeasures(model)[["cfi"]]
  )
  expect_null(find_value(fit_group, "Loglikelihood user model"))
  expect_null(find_value(fit_group, "Akaike information criterion"))
})

test_that("lavaan without fit measures warns but works", {
  skip_if_not_installed("lavaan", "0.6-17")

  model <- lavaan::cfa(
    HS_model,
    data = lavaan::HolzingerSwineford1939, test = "none"
  )
  pe <- lavaan::parameterEstimates(model, standardized = TRUE)

  expect_warning(result <- tidy_stats(model), "[Ff]it measures not available")
  expect_estimates(result, "Latent variables", pe[pe$op == "=~", ])
})

# sem() -------------------------------------------------------------------

test_that("lavaan mediation works", {
  skip_if_not_installed("lavaan", "0.6-17")

  model <- lavaan::sem(
    "
      x3 ~ c*x1 + b*x2
      x2 ~ a*x1
      ab := a*b
      total := c + (a*b)
    ",
    data = lavaan::HolzingerSwineford1939
  )
  result <- tidy_stats(model)
  pe <- lavaan::parameterEstimates(model, standardized = TRUE)

  expect_equal(result$method, "Structural equation model")
  expect_model_test(result, model)
  expect_estimates(result, "Regressions", pe[pe$op == "~", ])
  expect_estimates(result, "Defined parameters", pe[pe$op == ":=", ])
})

test_that("lavaan defined parameters work with groups and levels", {
  skip_if_not_installed("lavaan", "0.6-17")

  model_groups <- lavaan::sem(
    "
      x3 ~ c(b1, b2)*x2
      x2 ~ c(a1, a2)*x1
      ab1 := a1*b1
      ab2 := a2*b2
      difference := ab1 - ab2
    ",
    data = lavaan::HolzingerSwineford1939, group = "school"
  )
  model_levels <- lavaan::sem(
    "
      level: 1
      y1 ~ w*x1
      level: 2
      y1 ~ b*w1
      difference := b - w
    ",
    data = lavaan::Demo.twolevel, cluster = "cluster"
  )

  for (model in list(model_groups, model_levels)) {
    pe <- lavaan::parameterEstimates(model, standardized = TRUE)
    result <- tidy_stats(model)
    names <- vapply(result$groups, function(group) group$name, character(1))

    expect_equal(sum(names == "Defined parameters"), 1)
    expect_estimates(result, "Defined parameters", pe[pe$op == ":=", ])
  }
})

test_that("lavaan two-level works", {
  skip_if_not_installed("lavaan", "0.6-17")

  model <- lavaan::sem(
    "
      level: 1
      fw =~ y1 + y2 + y3
      fw ~ x1 + x2 + x3
      level: 2
      fb =~ y1 + y2 + y3
      fb ~ w1 + w2
    ",
    data = lavaan::Demo.twolevel, cluster = "cluster"
  )
  result <- tidy_stats(model)
  pe <- lavaan::parameterEstimates(model, standardized = TRUE)

  expect_model_test(result, model)
  expect_equal(
    find_value(find_group(result, "Model Test User Model"), "clusters"),
    length(unique(lavaan::Demo.twolevel$cluster))
  )

  levels <- find_group(result, "Levels")$groups
  expect_equal(levels[[1]]$name, "within")
  expect_equal(levels[[2]]$name, "cluster")
  for (l in 1:2) {
    level_pe <- pe[pe$level == l, ]
    expect_estimates(
      levels[[l]], "Latent variables", level_pe[level_pe$op == "=~", ]
    )
    expect_estimates(
      levels[[l]], "Regressions", level_pe[level_pe$op == "~", ]
    )
  }
})

test_that("lavaan level labels in the model syntax work", {
  skip_if_not_installed("lavaan", "0.6-17")

  fit <- function(within, between) {
    lavaan::sem(
      paste0(
        "level: ", within, "\nfw =~ y1 + y2 + y3\n",
        "level: ", between, "\nfb =~ y1 + y2 + y3\n"
      ),
      data = lavaan::Demo.twolevel, cluster = "cluster"
    )
  }

  expect_equal(
    find_group(tidy_stats(fit("within", "cluster")), "Levels"),
    find_group(tidy_stats(fit(1, 2)), "Levels")
  )
})

test_that("lavaan two-level multigroup works", {
  skip_if_not_installed("lavaan", "0.6-17")

  data <- lavaan::Demo.twolevel
  data$group <- ifelse(data$cluster %% 2 == 0, "A", "B")
  # The between-level variances in this model are negative, which is a warning
  model <- suppressWarnings(lavaan::sem(
    "
      group: A
      level: 1
      fw =~ y1 + y2 + y3
      level: 2
      fb =~ y1 + y2 + y3
      group: B
      level: 1
      fw =~ y1 + y2 + y3
      level: 2
      fb =~ y1 + y2 + y3
    ",
    data = data, cluster = "cluster", group = "group"
  ))
  result <- tidy_stats(model)
  pe <- lavaan::parameterEstimates(model, standardized = TRUE)

  # Counts are totals across the groups
  model_test <- find_group(result, "Model Test User Model")
  expect_equal(find_value(model_test, "observations"), nrow(data))
  expect_equal(
    find_value(model_test, "clusters"), length(unique(data$cluster))
  )

  levels <- find_group(result, "Levels")$groups
  expect_equal(levels[[1]]$name, "within")
  expect_equal(levels[[2]]$name, "cluster")
  for (l in 1:2) {
    groups <- find_group(levels[[l]], "Groups")$groups
    expect_length(groups, 2)
    for (g in 1:2) {
      expect_estimates(
        groups[[g]], "Latent variables",
        pe[pe$block == (g - 1) * 2 + l & pe$op == "=~", ]
      )
    }
  }
})
