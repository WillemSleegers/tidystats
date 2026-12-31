#' @describeIn tidy_stats tidy_stats method for class 'lme'
#' @export
tidy_stats.lme <- function(x, args = NULL) {
  return(tidy_nlme_mixed_model(x, method = "Linear mixed-effects model"))
}

#' @describeIn tidy_stats tidy_stats method for class 'nlme'
#' @export
tidy_stats.nlme <- function(x, args = NULL) {
  return(tidy_nlme_mixed_model(x, method = "Nonlinear mixed-effects model"))
}

#' @describeIn tidy_stats tidy_stats method for class 'gls'
#' @export
tidy_stats.gls <- function(x, args = NULL) {
  # gnls() models inherit from gls
  if (inherits(x, "gnls")) {
    method <- "Nonlinear model using generalized least squares"
  } else {
    method <- "Linear model using generalized least squares"
  }

  analysis <- list(
    name = nlme_formula(x),
    method = method,
    estimator = x$method
  )

  summary <- summary(x)

  # Model
  group <- nlme_model_group(x, summary)
  group$statistics <- add_statistic(
    group$statistics, "residual df", x$dims$N - x$dims$p, "df", "res."
  )
  analysis$groups <- append(analysis$groups, list(group))

  # Coefficients
  analysis$groups <- append(
    analysis$groups,
    list(nlme_coefficients_group(stats::coef(summary)))
  )

  # Correlations
  if (length(summary$corBeta) > 1) {
    analysis$groups <- append(
      analysis$groups,
      list(nlme_correlations_group(tidy_matrix(summary$corBeta)))
    )
  }

  # Correlation structure and variance function
  analysis$groups <- append(analysis$groups, nlme_structure_groups(x))

  analysis <- add_package_info(analysis, "nlme")

  return(analysis)
}

#' @describeIn tidy_stats tidy_stats method for class 'anova.lme'
#' @export
tidy_stats.anova.lme <- function(x, args = NULL) {
  analysis <- list(method = "ANOVA")

  # The table contains either a comparison of models or tests of terms
  model_comparison <- "Model" %in% colnames(x)
  groups <- list(name = ifelse(model_comparison, "Models", "Terms"))

  names <- rownames(x)
  df_denominator <- x$denDF

  # Some information is only available in the text printed above the table
  label <- attr(x, "label")

  if (!is.null(label)) {
    # The denominator degrees of freedom of gls() models
    if (is.null(df_denominator) && detect_string(label, "Denom\\. DF:")) {
      df_denominator <- rep(
        as.numeric(extract_string(label, "(?<=Denom\\. DF: )[0-9.]+")),
        nrow(x)
      )
    }

    # The name of the test when using the Terms or L argument
    if (detect_string(label, "F-test for: ")) {
      names <- trimws(extract_string(label, "(?<=F-test for: ).*"))
    } else if (detect_string(label, "linear combination")) {
      names <- "Linear combination(s)"
    }
  }

  for (i in seq_len(nrow(x))) {
    group <- list(name = names[i])

    group$statistics <- list() |>
      add_statistic("AIC", x$AIC[i]) |>
      add_statistic("BIC", x$BIC[i]) |>
      add_statistic("log likelihood", x$logLik[i], "l") |>
      add_statistic("likelihood ratio", x$L.Ratio[i], "LR") |>
      add_statistic("df", x$df[i]) |>
      add_statistic("df numerator", x$numDF[i], "df", "num.") |>
      add_statistic("df denominator", df_denominator[i], "df", "den.") |>
      add_statistic("statistic", x$`F-value`[i], "F") |>
      add_statistic("p", x$`p-value`[i])

    groups$groups <- append(groups$groups, list(group))
  }

  analysis$groups <- append(analysis$groups, list(groups))

  analysis <- add_package_info(analysis, "nlme")

  return(analysis)
}

# Helpers -----------------------------------------------------------------

# lme() and nlme() models have the same components
tidy_nlme_mixed_model <- function(x, method) {
  analysis <- list(
    name = nlme_formula(x),
    method = method,
    estimator = x$method
  )

  summary <- summary(x)

  # Model
  analysis$groups <- append(
    analysis$groups,
    list(nlme_model_group(x, summary))
  )

  # Random effects
  analysis$groups <- append(
    analysis$groups,
    list(nlme_random_effects_group(x))
  )

  # Correlation structure and variance function
  analysis$groups <- append(analysis$groups, nlme_structure_groups(x))

  # Fixed effects
  group <- list(name = "Fixed effects")
  group$groups <- list(nlme_coefficients_group(stats::coef(summary)))

  if (length(summary$corFixed) > 1) {
    group$groups <- append(
      group$groups,
      list(nlme_correlations_group(tidy_matrix(summary$corFixed)))
    )
  }

  analysis$groups <- append(analysis$groups, list(group))

  analysis <- add_package_info(analysis, "nlme")

  return(analysis)
}

nlme_formula <- function(x) {
  return(paste(trimws(deparse(stats::formula(x))), collapse = " "))
}

nlme_model_group <- function(x, summary) {
  group <- list(name = "Model")

  group$statistics <- list() |>
    add_statistic("N", x$dims$N) |>
    add_statistic("AIC", summary$AIC) |>
    add_statistic("BIC", summary$BIC) |>
    add_statistic("log likelihood", as.numeric(summary$logLik), "l") |>
    add_statistic("sigma", summary$sigma, "s", "res.")

  return(group)
}

nlme_random_effects_group <- function(x) {
  group_RE <- list(name = "Random effects")

  # The grouping factors are stored from the innermost to the outermost factor,
  # while nlme prints them the other way around
  RE <- x$modelStruct$reStruct
  Q <- length(RE)

  for (i in rev(seq_len(Q))) {
    # Name nested factors like summary() does (e.g., "Side %in% Dog")
    group <- list(name = paste(names(RE)[i:Q], collapse = " %in% "))
    group$statistics <- add_statistic(list(), "N", x$dims$ngrps[[i]])

    # The matrix is relative to the residual variance. Don't use the output of
    # VarCorr() on the model because its values are rounded.
    covariances <- as.matrix(RE[[i]])
    variances <- diag(covariances) * x$sigma^2
    group_variances <- list(name = "Variances")

    for (j in seq_along(variances)) {
      group_variance <- list(name = rownames(covariances)[j])
      group_variance$statistics <- list() |>
        add_statistic("standard deviation", sqrt(variances[[j]]), "SD") |>
        add_statistic("variance", variances[[j]], "var")

      group_variances$groups <- append(
        group_variances$groups, list(group_variance)
      )
    }

    group$groups <- list(group_variances)

    correlations <- nlme_random_correlations(RE[[i]])

    if (!is.null(correlations)) {
      group$groups <- append(
        group$groups, list(nlme_correlations_group(correlations))
      )
    }

    group_RE$groups <- append(group_RE$groups, list(group))
  }

  group <- list(name = "Residual")
  group$statistics <- list() |>
    add_statistic("standard deviation", x$sigma, "SD") |>
    add_statistic("variance", x$sigma^2, "var")

  group_RE$groups <- append(group_RE$groups, list(group))

  return(group_RE)
}

# Returns a data frame with the estimated correlations between random effects,
# or NULL if there are none. Correlations that are zero by design are left out.
nlme_random_correlations <- function(x) {
  if (inherits(x, "pdBlocked")) {
    return(do.call(rbind, lapply(x, nlme_random_correlations)))
  }

  # Don't use corMatrix() because it doesn't always return names
  covariances <- as.matrix(x)

  if (inherits(x, c("pdDiag", "pdIdent")) || nrow(covariances) < 2) {
    return(NULL)
  }

  return(tidy_matrix(stats::cov2cor(covariances)))
}

nlme_coefficients_group <- function(coefs) {
  groups <- list(name = "Coefficients")

  for (i in seq_len(nrow(coefs))) {
    group <- list(name = rownames(coefs)[i])

    group$statistics <- list() |>
      add_statistic("estimate", coefs[i, "Value"], "b") |>
      add_statistic("SE", coefs[i, "Std.Error"])

    # gls() models don't have degrees of freedom per coefficient
    if ("DF" %in% colnames(coefs)) {
      group$statistics <- add_statistic(
        group$statistics, "df", coefs[i, "DF"]
      )
    }

    group$statistics <- group$statistics |>
      add_statistic("statistic", coefs[i, "t-value"], "t") |>
      add_statistic("p", coefs[i, "p-value"])

    groups$groups <- append(groups$groups, list(group))
  }

  return(groups)
}

nlme_correlations_group <- function(pairs) {
  groups <- list(name = "Correlations")

  for (i in seq_len(nrow(pairs))) {
    group <- list(
      names = list(list(name = pairs$name1[i]), list(name = pairs$name2[i]))
    )
    group$statistics <- add_statistic(
      list(), "correlation", pairs$value[i], "r"
    )

    groups$groups <- append(groups$groups, list(group))
  }

  return(groups)
}

# Returns a list with a group for the correlation structure (e.g., corAR1())
# and one for the variance function (e.g., varIdent()), if the model has them
nlme_structure_groups <- function(x) {
  groups <- list()

  cor_struct <- x$modelStruct$corStruct
  var_struct <- x$modelStruct$varStruct

  if (!is.null(cor_struct)) {
    groups <- append(groups, nlme_structure_group(
      "Correlation structure", nlme_correlation_parameters(cor_struct)
    ))
  }

  if (!is.null(var_struct)) {
    groups <- append(groups, nlme_structure_group(
      "Variance function", nlme_variance_parameters(var_struct)
    ))
  }

  return(groups)
}

# Returns a data frame with the parameters of a correlation structure
nlme_correlation_parameters <- function(x) {
  coefs <- stats::coef(x, unconstrained = FALSE)

  if (length(coefs) == 0) {
    return(NULL)
  }

  # The correlations of corSymm() don't have names. Use the same names as
  # intervals(), i.e., cor(1,2), cor(1,3), and so on.
  if (is.null(names(coefs))) {
    n <- (1 + sqrt(1 + 8 * length(coefs))) / 2
    pairs <- which(lower.tri(diag(n)), arr.ind = TRUE)
    names(coefs) <- paste0("cor(", pairs[, "col"], ",", pairs[, "row"], ")")
  }

  parameters <- data.frame(
    group = names(coefs),
    name = tolower(sub("[0-9]+$", "", names(coefs))),
    # The order of the parameters of corARMA(), e.g., the 1 in Phi1
    subscript = ifelse(
      grepl("^(Phi|Theta)[0-9]+$", names(coefs)),
      sub("^[A-Za-z]+", "", names(coefs)),
      NA
    ),
    value = unname(coefs)
  )
  parameters$name[startsWith(names(coefs), "cor(")] <- "correlation"

  return(parameters)
}

# Returns a data frame with the parameters of a variance function. This includes
# the parameters that are fixed (e.g., the reference group), because nlme prints
# them as well.
nlme_variance_parameters <- function(x) {
  if (inherits(x, "varComb")) {
    # Name the parameters like nlme does (e.g., "A.Male")
    parameters <- lapply(names(x), function(name) {
      component <- nlme_variance_parameters(x[[name]])
      if (!is.null(component)) {
        component$group <- paste(name, component$group, sep = ".")
      }
      component
    })

    return(do.call(rbind, parameters))
  }

  coefs <- stats::coef(x, unconstrained = FALSE, allCoef = TRUE)

  # Some variance functions don't have parameters (e.g., varFixed())
  if (length(coefs) == 0) {
    return(NULL)
  }

  if (is.matrix(coefs)) {
    # Functions with two parameters have a column for each group, if there are
    # any
    group <- rep(colnames(coefs), each = nrow(coefs))
    name <- rep(rownames(coefs), times = ncol(coefs))
  } else {
    group <- names(coefs)
    name <- switch(class(x)[1],
      varIdent = "SD ratio",
      varPower = "power",
      varExp = "exponent",
      names(coefs)
    )
  }

  name[name == "const"] <- "constant"
  name[name == "prop"] <- "proportion"

  return(data.frame(
    group = group, name = name, subscript = NA, value = as.vector(coefs)
  ))
}

nlme_structure_group <- function(name, parameters) {
  if (is.null(parameters)) {
    return(list())
  }

  groups <- list(name = name)

  for (group_name in unique(parameters$group)) {
    group <- list(name = group_name, statistics = list())

    for (i in which(parameters$group == group_name)) {
      parameter <- parameters$name[i]

      group$statistics <- add_statistic(
        group$statistics, parameter, parameters$value[i],
        symbol = switch(parameter,
          correlation = "r",
          phi = symbol("phi"),
          rho = symbol("rho"),
          theta = symbol("theta")
        ),
        subscript = parameters$subscript[i]
      )
    }

    groups$groups <- append(groups$groups, list(group))
  }

  return(list(groups))
}
