#' @describeIn tidy_stats tidy_stats method for class 'lavaan'
#' @export
tidy_stats.lavaan <- function(x, args = NULL) {
  analysis <- list()

  if (lavaan::lavInspect(x, "options")$model.type == "cfa") {
    analysis$method <- "Confirmatory factor analysis"
  } else {
    analysis$method <- "Structural equation model"
  }

  fit_measures <- TRUE
  standardized <- TRUE
  if (!is.null(args)) {
    if (!is.null(args$fit.measures)) {
      fit_measures <- args$fit.measures
    }

    if (!is.null(args$standardized)) {
      standardized <- args$standardized
    }
  }

  # Use the same settings as lavaan's summary(), so that the parameters match
  # those in the printed output
  pe <- lavaan::parameterEstimates(
    x,
    standardized = standardized,
    remove.system.eq = TRUE, remove.eq = TRUE, remove.ineq = TRUE,
    remove.def = FALSE, remove.unused = TRUE
  )

  # Model Test User Model
  group <- list(name = "Model Test User Model")

  statistics <- add_statistic(list(), "k", lavaan::lavInspect(x, "npar"))

  statistics <- add_statistic(
    statistics,
    "observations", sum(unlist(lavaan::lavTech(x, "nobs"))), "n"
  )

  if (lavaan::lavInspect(x, "nlevels") > 1L) {
    statistics <- add_statistic(
      statistics,
      "clusters", sum(unlist(lavaan::lavTech(x, "nclusters"))),
      symbol = "n", subscript = "cluster"
    )
  }

  statistics <- statistics |>
    add_statistic(
      "statistic",
      lavaan::lavInspect(x, "test")$standard$stat,
      paste0(intToUtf8(0x03c7), intToUtf8(0x00b2))
    ) |>
    add_statistic("df", lavaan::lavInspect(x, "test")$standard$df) |>
    add_statistic("p", lavaan::lavInspect(x, "test")$standard$pvalue)

  group$statistics <- statistics

  analysis$groups <- append(analysis$groups, list(group))

  # Fit measures
  if (fit_measures) {
    group <- list(name = "Fit measures")

    # As a list, so that measures lavaan does not provide (e.g., the
    # log-likelihood of models with ordered data) are NULL and get skipped
    fit <- as.list(get_fit_measures(x))

    group$statistics <- list() |>
      add_statistic("Comparative fit index", fit[["cfi"]], symbol = "CFI") |>
      add_statistic("Tucker-Lewis Index", fit[["tli"]], symbol = "TLI") |>
      add_statistic(
        "Loglikelihood user model", fit[["logl"]],
        symbol = "l", subscript = "H0"
      ) |>
      add_statistic(
        "Loglikelihood unrestricted model",
        fit[["unrestricted.logl"]],
        symbol = "l", subscript = "H1"
      ) |>
      add_statistic(
        "Akaike information criterion", fit[["aic"]],
        symbol = "AIC"
      ) |>
      add_statistic(
        "Bayesian information criterion", fit[["bic"]],
        symbol = "BIC"
      ) |>
      add_statistic(
        "Sample-size adjusted Bayesian information criterion", fit[["bic2"]],
        symbol = "SABIC"
      ) |>
      add_statistic(
        "Root mean square error of approximation", fit[["rmsea"]],
        symbol = "RMSEA",
        interval = "CI", level = fit[["rmsea.ci.level"]],
        lower = fit[["rmsea.ci.lower"]], upper = fit[["rmsea.ci.upper"]]
      ) |>
      add_statistic(
        "p (RMSEA <= 0.050)", fit[["rmsea.pvalue"]],
        symbol = "p",
        subscript = "RMSEA <= 0.050"
      ) |>
      add_statistic(
        "p (RMSEA >= 0.080)", fit[["rmsea.notclose.pvalue"]],
        symbol = "p", subscript = "RMSEA >= 0.080"
      ) |>
      add_statistic(
        "Standardized root mean square residual", fit[["srmr"]],
        symbol = "SRMR"
      )

    analysis$groups <- append(analysis$groups, list(group))
  }

  if (lavaan::lavInspect(x, "nlevels") > 1L) {
    group_levels <- list(name = "Levels")

    for (l in 1:lavaan::lavInspect(x, "nlevels")) {
      group <- list(name = lavaan::lavInspect(x, "level.label")[l])

      if (lavaan::lavInspect(x, "ngroups") > 1) {
        group <- add_group(group, x, pe, level = l)
      } else {
        group <- add_parameter_estimates(group, pe[pe$block == l, ])
      }
      group_levels$groups <- append(group_levels$groups, list(group))
    }
    analysis$groups <- append(analysis$groups, list(group_levels))
  } else {
    if (lavaan::lavInspect(x, "ngroups") > 1) {
      analysis <- add_group(analysis, x, pe)
    } else {
      analysis <- add_parameter_estimates(analysis, pe)
    }
  }

  # Defined parameters do not belong to a specific group or level, so add them
  # separately if the other parameters are split by group or level
  if (
    lavaan::lavInspect(x, "nlevels") > 1L ||
      lavaan::lavInspect(x, "ngroups") > 1L
  ) {
    def_pars <- pe[pe$op == ":=", ]

    if (nrow(def_pars) > 0) {
      analysis <- add_defined_parameters(analysis, def_pars)
    }
  }

  # Additional information
  analysis$estimator <- lavaan::lavInspect(x, "options")$estimator

  return(analysis)
}

# fitMeasures() throws an error when there are no fit measures (e.g., because
# the model did not converge). Turn it into a warning, like lavaan's summary(),
# so that the rest of the output is still saved.
get_fit_measures <- function(x) {
  tryCatch(
    lavaan::fitMeasures(x),
    error = function(e) {
      warning("Fit measures not available: ", conditionMessage(e), call. = FALSE)
      NULL
    }
  )
}

# Select the parameters by block number rather than by the group and level
# columns. Those columns contain labels if the model syntax does (e.g.,
# "group: A"), and lavaan matches the groups in the syntax to the groups in the
# data by position, not by label. Blocks are ordered by group, then by level.
add_group <- function(list, x, pe, level = 1) {
  nlevels <- lavaan::lavInspect(x, "nlevels")
  group_groups <- list(name = "Groups")

  for (g in 1:lavaan::lavInspect(x, "ngroups")) {
    group <- list(name = lavaan::lavInspect(x, "group.label")[g])

    # Model test user model
    group_model <- list(name = "Model Test User Model")

    group_model$statistics <- list() |>
      add_statistic("n", lavaan::lavTech(x, "nobs")[[g]]) |>
      add_statistic(
        "statistic",
        lavaan::lavInspect(x, "test")$standard$stat.group[[g]],
        paste0(intToUtf8(0x03c7), intToUtf8(0x00b2))
      )

    group$groups <- append(group$groups, list(group_model))

    # Parameter estimates
    group_pe <- pe[pe$block == (g - 1) * nlevels + level, ]
    group <- add_parameter_estimates(group, group_pe)
    group_groups$groups <- append(group_groups$groups, list(group))
  }

  list$groups <- append(list$groups, list(group_groups))

  return(list)
}

add_parameter_estimates <- function(list, pe) {
  # Latent variables
  latent_vars <- pe[pe$op == "=~", ]

  if (nrow(latent_vars) > 0) {
    list <- add_latent_vars(list, latent_vars)
  }

  # Regressions
  regressions <- pe[pe$op == "~", ]

  if (nrow(regressions) > 0) {
    list <- add_regressions(list, regressions)
  }

  # Covariances
  covariances <- pe[pe$lhs != pe$rhs & pe$op == "~~", ]

  if (nrow(covariances) > 0) {
    list <- add_covariances(list, covariances)
  }

  # Intercepts
  intercepts <- pe[pe$op == "~1", ]

  if (nrow(intercepts) > 0) {
    list <- add_intercepts(list, intercepts)
  }

  # Variances
  variances <- pe[pe$lhs == pe$rhs & pe$op == "~~", ]

  if (nrow(variances) > 0) {
    list <- add_variances(list, variances)
  }

  # Defined parameters
  def_pars <- pe[pe$op == ":=", ]

  if (nrow(def_pars) > 0) {
    list <- add_defined_parameters(list, def_pars)
  }

  return(list)
}

add_latent_vars <- function(list, pe) {
  groups <- list(name = "Latent variables")

  for (i in seq_len(nrow(pe))) {
    group <- list(name = paste(pe$lhs[i], "=~", pe$rhs[i]))

    group$statistics <- list() |>
      add_statistic("estimate", pe$est[i], "b") |>
      add_statistic("standard error", pe$se[i], "SE") |>
      add_statistic("statistic", pe$z[i], "z") |>
      add_statistic("p", pe$p[i]) |>
      add_statistic(
        "standardized estimate (lv)", pe$std.lv[i],
        symbol = intToUtf8(0x03b2), subscript = "lv"
      ) |>
      add_statistic(
        "standardized estimate (all)", pe$std.all[i],
        symbol = intToUtf8(0x03b2), subscript = "all"
      )

    groups$groups <- append(groups$groups, list(group))
  }

  list$groups <- append(list$groups, list(groups))

  return(list)
}

add_regressions <- function(list, pe) {
  groups <- list(name = "Regressions")

  for (i in seq_len(nrow(pe))) {
    group <- list(name = paste(pe$lhs[i], "~", pe$rhs[i]))

    group$statistics <- list() |>
      add_statistic("estimate", pe$est[i], "b") |>
      add_statistic("standard error", pe$se[i], "SE") |>
      add_statistic("statistic", pe$z[i], "z") |>
      add_statistic("p", pe$p[i]) |>
      add_statistic(
        "standardized estimate (lv)", pe$std.lv[i],
        symbol = intToUtf8(0x03b2), subscript = "lv"
      ) |>
      add_statistic(
        "standardized estimate (all)", pe$std.all[i],
        symbol = intToUtf8(0x03b2), subscript = "all"
      )

    groups$groups <- append(groups$groups, list(group))
  }

  list$groups <- append(list$groups, list(groups))

  return(list)
}

add_covariances <- function(list, pe) {
  groups <- list(name = "Covariances")

  for (i in seq_len(nrow(pe))) {
    group <- list(name = paste(pe$lhs[i], "~~", pe$rhs[i]))

    group$statistics <- list() |>
      add_statistic("estimate", pe$est[i], "b") |>
      add_statistic("standard error", pe$se[i], "SE") |>
      add_statistic("statistic", pe$z[i], "z") |>
      add_statistic("p", pe$p[i]) |>
      add_statistic(
        "standardized estimate (lv)", pe$std.lv[i],
        symbol = intToUtf8(0x03b2), subscript = "lv"
      ) |>
      add_statistic(
        "standardized estimate (all)", pe$std.all[i],
        symbol = intToUtf8(0x03b2), subscript = "all"
      )

    groups$groups <- append(groups$groups, list(group))
  }

  list$groups <- append(list$groups, list(groups))

  return(list)
}

add_intercepts <- function(list, pe) {
  groups <- list(name = "Intercepts")

  for (i in seq_len(nrow(pe))) {
    group <- list(name = paste(pe$lhs[i]))

    group$statistics <- list() |>
      add_statistic("estimate", pe$est[i], "b") |>
      add_statistic("standard error", pe$se[i], "SE") |>
      add_statistic("statistic", pe$z[i], "z") |>
      add_statistic("p", pe$p[i]) |>
      add_statistic(
        "standardized estimate (lv)", pe$std.lv[i],
        symbol = intToUtf8(0x03b2), subscript = "lv"
      ) |>
      add_statistic(
        "standardized estimate (all)", pe$std.all[i],
        symbol = intToUtf8(0x03b2), subscript = "all"
      )

    groups$groups <- append(groups$groups, list(group))
  }

  list$groups <- append(list$groups, list(groups))

  return(list)
}

add_variances <- function(list, pe) {
  groups <- list(name = "Variances")

  for (i in seq_len(nrow(pe))) {
    group <- list(name = paste(pe$lhs[i]))

    group$statistics <- list() |>
      add_statistic("estimate", pe$est[i], "b") |>
      add_statistic("standard error", pe$se[i], "SE") |>
      add_statistic("statistic", pe$z[i], "z") |>
      add_statistic("p", pe$p[i]) |>
      add_statistic(
        "standardized estimate (lv)", pe$std.lv[i],
        symbol = intToUtf8(0x03b2), subscript = "lv"
      ) |>
      add_statistic(
        "standardized estimate (all)", pe$std.all[i],
        symbol = intToUtf8(0x03b2), subscript = "all"
      )

    groups$groups <- append(groups$groups, list(group))
  }

  list$groups <- append(list$groups, list(groups))

  return(list)
}

add_defined_parameters <- function(list, pe) {
  groups <- list(name = "Defined parameters")

  for (i in seq_len(nrow(pe))) {
    group <- list(name = paste(pe$lhs[i], "~", pe$rhs[i]))

    group$statistics <- list() |>
      add_statistic("estimate", pe$est[i], "b") |>
      add_statistic("standard error", pe$se[i], "SE") |>
      add_statistic("statistic", pe$z[i], "z") |>
      add_statistic("p", pe$p[i]) |>
      add_statistic(
        "standardized estimate (lv)", pe$std.lv[i],
        symbol = intToUtf8(0x03b2), subscript = "lv"
      ) |>
      add_statistic(
        "standardized estimate (all)", pe$std.all[i],
        symbol = intToUtf8(0x03b2), subscript = "all"
      )

    groups$groups <- append(groups$groups, list(group))
  }

  list$groups <- append(list$groups, list(groups))

  return(list)
}
