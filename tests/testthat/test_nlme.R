# Compare against the values returned by nlme's own functions rather than
# hard-coded constants, so the tests verify tidy_stats's extraction independent
# of the nlme version.

# Helpers -----------------------------------------------------------------

expect_nlme_model <- function(x, model) {
  group <- find_group(x, "Model")

  expect_equal(x$estimator, model$method)
  expect_equal(x$package$name, "nlme")
  expect_equal(find_value(group, "N"), nobs(model))
  expect_equal(find_value(group, "AIC"), AIC(model))
  expect_equal(find_value(group, "BIC"), BIC(model))
  expect_equal(find_value(group, "log likelihood"), as.numeric(logLik(model)))
  expect_equal(find_value(group, "sigma"), sigma(model))
}

expect_nlme_coefficients <- function(x, model) {
  coefs <- coef(summary(model))
  groups <- find_group(x, "Coefficients")$groups

  expect_gt(nrow(coefs), 0)
  expect_length(groups, nrow(coefs))

  for (i in seq_len(nrow(coefs))) {
    expect_equal(groups[[i]]$name, rownames(coefs)[i])
    expect_equal(find_value(groups[[i]], "estimate"), coefs[i, "Value"])
    expect_equal(find_value(groups[[i]], "SE"), coefs[i, "Std.Error"])
    expect_equal(find_value(groups[[i]], "statistic"), coefs[i, "t-value"])
    expect_equal(find_value(groups[[i]], "p"), coefs[i, "p-value"])
    if ("DF" %in% colnames(coefs)) {
      expect_equal(find_value(groups[[i]], "df"), coefs[i, "DF"])
    }
  }
}

# VarCorr() returns rounded values as text, so use a tolerance. The rows of the
# grouping factor have to be selected in case of multiple grouping factors.
expect_nlme_variances <- function(x, model, rows) {
  vc <- nlme::VarCorr(model)[rows, , drop = FALSE]
  groups <- find_group(x, "Variances")$groups

  expect_equal(group_names_of(list(groups = groups)), rownames(vc))

  for (i in seq_len(nrow(vc))) {
    expect_equal(
      find_value(groups[[i]], "standard deviation"),
      as.numeric(vc[i, "StdDev"]),
      tolerance = 1e-4
    )
    expect_equal(
      find_value(groups[[i]], "variance"), as.numeric(vc[i, "Variance"]),
      tolerance = 1e-4
    )
  }
}

expect_parameters_group <- function(x, coefs, name) {
  expect_gt(length(coefs), 0)
  expect_equal(group_names_of(x), names(coefs))
  for (i in seq_along(coefs)) {
    expect_length(x$groups[[i]]$statistics, 1)
    expect_equal(find_value(x$groups[[i]], name), coefs[[i]])
  }
}

expect_anova_table <- function(x, table, columns) {
  expect_gt(nrow(table), 0)
  expect_length(x$groups, nrow(table))
  for (i in seq_len(nrow(table))) {
    for (name in names(columns)) {
      value <- table[[columns[[name]]]][i]
      if (is.na(value)) {
        expect_null(find_value(x$groups[[i]], name))
      } else {
        expect_equal(find_value(x$groups[[i]], name), value)
      }
    }
  }
}

model_columns <- c(
  "df" = "df", "AIC" = "AIC", "BIC" = "BIC", "log likelihood" = "logLik"
)
test_columns <- c("likelihood ratio" = "L.Ratio", "p" = "p-value")
term_columns <- c(
  "df numerator" = "numDF", "df denominator" = "denDF",
  "statistic" = "F-value", "p" = "p-value"
)

# lme() -------------------------------------------------------------------

test_that("nlme lme with a random intercept works", {
  skip_if_not_installed("nlme")

  model <- nlme::lme(
    distance ~ age + Sex,
    data = nlme::Orthodont, random = ~1
  )
  result <- tidy_stats(model)
  RE <- find_group(result, "Random effects")
  FE <- find_group(result, "Fixed effects")

  expect_equal(result$name, "distance ~ age + Sex")
  expect_equal(result$method, "Linear mixed-effects model")
  expect_equal(
    group_names_of(result), c("Model", "Random effects", "Fixed effects")
  )
  expect_nlme_model(result, model)
  expect_nlme_coefficients(FE, model)
  expect_correlations(
    find_group(FE, "Correlations"), summary(model)$corFixed
  )

  expect_equal(group_names_of(RE), c("Subject", "Residual"))
  subject <- find_group(RE, "Subject")
  expect_equal(
    find_value(subject, "N"), length(unique(nlme::Orthodont$Subject))
  )
  expect_nlme_variances(subject, model, 1)
  expect_equal(group_names_of(subject), "Variances")

  residual <- find_group(RE, "Residual")
  expect_equal(find_value(residual, "standard deviation"), sigma(model))
  expect_equal(find_value(residual, "variance"), sigma(model)^2)
})

test_that("nlme lme with random slopes works", {
  skip_if_not_installed("nlme")

  model <- nlme::lme(
    distance ~ age,
    data = nlme::Orthodont, random = ~ age | Subject, method = "ML"
  )
  result <- tidy_stats(model)
  subject <- find_group(find_group(result, "Random effects"), "Subject")

  expect_equal(result$estimator, "ML")
  expect_nlme_model(result, model)
  expect_nlme_variances(subject, model, 1:2)
  expect_correlations(
    find_group(subject, "Correlations"), cov2cor(nlme::getVarCov(model))
  )
})

test_that("nlme lme saves all correlations of three random effects", {
  skip_if_not_installed("nlme")

  # A compound symmetry structure, so that the model is easy to fit
  model <- nlme::lme(
    yield ~ nitro,
    data = nlme::Oats,
    random = list(Block = nlme::pdCompSymm(~ Variety - 1))
  )
  result <- tidy_stats(model)
  block <- find_group(find_group(result, "Random effects"), "Block")

  expect_nlme_variances(block, model, 1:3)
  expect_correlations(
    find_group(block, "Correlations"), cov2cor(nlme::getVarCov(model))
  )
})

test_that("nlme lme with nested grouping factors works", {
  skip_if_not_installed("nlme")

  model <- nlme::lme(
    pixel ~ day + I(day^2),
    data = nlme::Pixel, random = list(Dog = ~day, Side = ~1)
  )
  result <- tidy_stats(model)
  RE <- find_group(result, "Random effects")

  expect_equal(group_names_of(RE), c("Dog", "Side %in% Dog", "Residual"))

  dog <- find_group(RE, "Dog")
  expect_equal(find_value(dog, "N"), model$dims$ngrps[["Dog"]])
  expect_nlme_variances(dog, model, 2:3)
  expect_correlations(
    find_group(dog, "Correlations"),
    cov2cor(as.matrix(model$modelStruct$reStruct$Dog))
  )

  side <- find_group(RE, "Side %in% Dog")
  expect_equal(find_value(side, "N"), model$dims$ngrps[["Side"]])
  expect_nlme_variances(side, model, 5)
  expect_equal(group_names_of(side), "Variances")
})

test_that("nlme lme leaves out correlations that are zero by design", {
  skip_if_not_installed("nlme")

  model <- nlme::lme(
    distance ~ age,
    data = nlme::Orthodont, random = nlme::pdDiag(~age)
  )
  subject <- find_group(
    find_group(tidy_stats(model), "Random effects"), "Subject"
  )

  expect_nlme_variances(subject, model, 1:2)
  expect_equal(group_names_of(subject), "Variances")

  # Only the correlations within a block are estimated
  model <- nlme::lme(
    yield ~ nitro,
    data = nlme::Oats,
    random = list(Block = nlme::pdBlocked(
      list(nlme::pdIdent(~1), nlme::pdCompSymm(~ Variety - 1))
    ))
  )
  block <- find_group(
    find_group(tidy_stats(model), "Random effects"), "Block"
  )

  expect_nlme_variances(block, model, 1:4)
  expect_correlations(
    find_group(block, "Correlations"),
    cov2cor(nlme::getVarCov(model))[2:4, 2:4]
  )
})

test_that("nlme lme with one fixed effect works", {
  skip_if_not_installed("nlme")

  model <- nlme::lme(distance ~ 1, data = nlme::Orthodont, random = ~1)
  FE <- find_group(tidy_stats(model), "Fixed effects")

  expect_nlme_coefficients(FE, model)
  expect_equal(group_names_of(FE), "Coefficients")
})

test_that("nlme lme correlation structure and variance function work", {
  skip_if_not_installed("nlme")

  model <- nlme::lme(
    distance ~ Sex * I(age - 11),
    data = nlme::Orthodont, random = ~ 1 | Subject,
    correlation = nlme::corAR1(), weights = nlme::varIdent(form = ~ 1 | Sex)
  )
  result <- tidy_stats(model)

  expect_equal(
    group_names_of(result),
    c(
      "Model", "Random effects", "Correlation structure", "Variance function",
      "Fixed effects"
    )
  )
  expect_parameters_group(
    find_group(result, "Correlation structure"),
    coef(model$modelStruct$corStruct, unconstrained = FALSE),
    "phi"
  )

  variances <- coef(
    model$modelStruct$varStruct,
    unconstrained = FALSE, allCoef = TRUE
  )
  expect_equal(names(variances), c("Male", "Female"))
  expect_parameters_group(
    find_group(result, "Variance function"), variances, "SD ratio"
  )
})

test_that("nlme lme works when the formula is a local variable", {
  skip_if_not_installed("nlme")

  fit <- function() {
    formula <- distance ~ age
    nlme::lme(formula, data = nlme::Orthodont, random = ~1)
  }

  expect_equal(tidy_stats(fit())$name, "distance ~ age")
})

# nlme() ------------------------------------------------------------------

test_that("nlme nlme works", {
  skip_if_not_installed("nlme")

  model <- nlme::nlme(
    height ~ SSasymp(age, Asym, R0, lrc),
    data = datasets::Loblolly,
    fixed = Asym + R0 + lrc ~ 1, random = Asym ~ 1,
    start = c(Asym = 103, R0 = -8.5, lrc = -3.3)
  )
  result <- tidy_stats(model)
  FE <- find_group(result, "Fixed effects")
  seed <- find_group(find_group(result, "Random effects"), "Seed")

  expect_equal(result$name, "height ~ SSasymp(age, Asym, R0, lrc)")
  expect_equal(result$method, "Nonlinear mixed-effects model")
  expect_nlme_model(result, model)
  expect_nlme_coefficients(FE, model)
  expect_correlations(find_group(FE, "Correlations"), summary(model)$corFixed)
  expect_equal(find_value(seed, "N"), length(unique(datasets::Loblolly$Seed)))
  expect_nlme_variances(seed, model, 1)
  expect_equal(group_names_of(seed), "Variances")

  model <- nlme::nlme(
    height ~ SSasymp(age, Asym, R0, lrc),
    data = datasets::Loblolly,
    fixed = Asym + R0 + lrc ~ 1, random = nlme::pdDiag(Asym + lrc ~ 1),
    start = c(Asym = 103, R0 = -8.5, lrc = -3.3)
  )
  seed <- find_group(find_group(tidy_stats(model), "Random effects"), "Seed")

  expect_nlme_variances(seed, model, 1:2)
  expect_equal(group_names_of(seed), "Variances")
})

# gls() -------------------------------------------------------------------

test_that("nlme gls works", {
  skip_if_not_installed("nlme")

  model <- nlme::gls(
    follicles ~ sin(2 * pi * Time) + cos(2 * pi * Time),
    data = nlme::Ovary, correlation = nlme::corAR1(form = ~ 1 | Mare)
  )
  result <- tidy_stats(model)

  expect_equal(
    result$name, "follicles ~ sin(2 * pi * Time) + cos(2 * pi * Time)"
  )
  expect_equal(result$method, "Linear model using generalized least squares")
  expect_equal(
    group_names_of(result),
    c("Model", "Coefficients", "Correlations", "Correlation structure")
  )
  expect_nlme_model(result, model)
  expect_equal(
    find_value(find_group(result, "Model"), "residual df"),
    nrow(nlme::Ovary) - length(coef(model))
  )
  expect_nlme_coefficients(result, model)
  expect_correlations(
    find_group(result, "Correlations"), summary(model)$corBeta
  )
  expect_parameters_group(
    find_group(result, "Correlation structure"),
    coef(model$modelStruct$corStruct, unconstrained = FALSE),
    "phi"
  )
})

test_that("nlme gls with a general correlation structure works", {
  skip_if_not_installed("nlme")

  model <- nlme::gls(
    distance ~ Sex * I(age - 11),
    data = nlme::Orthodont, correlation = nlme::corSymm(form = ~ 1 | Subject),
    weights = nlme::varIdent(form = ~ 1 | age)
  )
  result <- tidy_stats(model)

  groups <- find_group(result, "Correlation structure")$groups
  m <- nlme::corMatrix(model$modelStruct$corStruct)[[1]]
  expect_length(groups, 6)
  for (group in groups) {
    digits <- regmatches(group$name, gregexpr("[0-9]", group$name))[[1]]
    pair <- as.numeric(digits)
    expect_equal(find_value(group, "correlation"), m[pair[1], pair[2]])
    expect_equal(group$statistics[[1]]$symbol, "r")
  }

  expect_parameters_group(
    find_group(result, "Variance function"),
    coef(model$modelStruct$varStruct, unconstrained = FALSE, allCoef = TRUE),
    "SD ratio"
  )
})

test_that("nlme correlation structure parameters are named", {
  skip_if_not_installed("nlme")

  # The names, symbols, and subscripts of the parameters
  labels <- function(structure) {
    structure <- nlme::Initialize(structure, data = nlme::Orthodont)
    group <- nlme_structure_group(
      "Correlation structure", nlme_correlation_parameters(structure)
    )[[1]]
    statistics <- lapply(group$groups, function(x) x$statistics[[1]])
    expect_equal(
      vapply(statistics, function(x) x$value, numeric(1)),
      as.vector(coef(structure, unconstrained = FALSE))
    )
    vapply(statistics, function(x) {
      paste(c(x$name, x$symbol, x$subscript), collapse = " ")
    }, character(1))
  }

  phi <- intToUtf8(0x03c6)
  rho <- intToUtf8(0x03c1)
  theta <- intToUtf8(0x03b8)
  form <- ~ 1 | Subject

  expect_equal(labels(nlme::corAR1(.1, form)), paste("phi", phi))
  expect_equal(labels(nlme::corCAR1(.1, ~ age | Subject)), paste("phi", phi))
  expect_equal(labels(nlme::corCompSymm(.1, form)), paste("rho", rho))
  expect_equal(
    labels(nlme::corARMA(c(.1, .2, .3), form, p = 2, q = 1)),
    c(paste("phi", phi, 1:2), paste("theta", theta, 1))
  )
  expect_equal(
    labels(nlme::corExp(c(3, .1), ~ age | Subject, nugget = TRUE)),
    c("range", "nugget")
  )
  expect_equal(labels(nlme::corSymm(1:6 / 20, form)), rep("correlation r", 6))
  expect_equal(
    labels(nlme::corNatural(1:6 / 20, form)), rep("correlation r", 6)
  )
})

test_that("nlme variance function parameters are named", {
  skip_if_not_installed("nlme")

  # A named vector with the values, e.g., "Male: power"
  parameters <- function(structure) {
    structure <- nlme::Initialize(structure, data = nlme::Orthodont)
    group <- nlme_structure_group(
      "Variance function", nlme_variance_parameters(structure)
    )[[1]]
    unlist(lapply(group$groups, function(x) {
      stats::setNames(
        vapply(x$statistics, function(y) y$value, numeric(1)),
        paste0(x$name, ": ", vapply(x$statistics, function(y) y$name, ""))
      )
    }))
  }

  expect_equal(
    parameters(nlme::varIdent(c(Female = .5), ~ 1 | Sex)),
    c("Male: SD ratio" = 1, "Female: SD ratio" = .5)
  )
  expect_equal(
    parameters(nlme::varPower(.3, ~age)), c("power: power" = .3)
  )
  expect_equal(
    parameters(nlme::varExp(c(Male = .1, Female = .2), ~ age | Sex)),
    c("Male: exponent" = .1, "Female: exponent" = .2)
  )
  expect_equal(
    parameters(nlme::varConstPower(2, .3, ~age)),
    c("const: constant" = 2, "power: power" = .3)
  )
  expect_equal(
    parameters(nlme::varConstPower(
      c(Male = 1, Female = 2), c(Male = .3, Female = .4), ~ age | Sex
    )),
    c(
      "Male: constant" = 1, "Male: power" = .3,
      "Female: constant" = 2, "Female: power" = .4
    )
  )
  expect_equal(
    parameters(nlme::varComb(
      nlme::varIdent(c(Female = .5), ~ 1 | Sex), nlme::varFixed(~age),
      nlme::varExp(.1, ~age)
    )),
    c("A.Male: SD ratio" = 1, "A.Female: SD ratio" = .5, "C.expon: exponent" = .1)
  )
})

test_that("nlme gls without correlations or structure parameters works", {
  skip_if_not_installed("nlme")

  model <- nlme::gls(
    distance ~ 1,
    data = nlme::Orthodont, weights = nlme::varFixed(~age)
  )
  result <- tidy_stats(model)

  expect_equal(group_names_of(result), c("Model", "Coefficients"))
  expect_nlme_coefficients(result, model)
})

test_that("nlme gnls works", {
  skip_if_not_installed("nlme")

  model <- nlme::gnls(
    weight ~ SSlogis(Time, Asym, xmid, scal),
    data = nlme::Soybean, weights = nlme::varPower()
  )
  result <- tidy_stats(model)

  expect_equal(
    result$method, "Nonlinear model using generalized least squares"
  )
  expect_nlme_model(result, model)
  expect_nlme_coefficients(result, model)
})

# anova() -----------------------------------------------------------------

test_that("nlme anova of terms works", {
  skip_if_not_installed("nlme")

  model <- nlme::lme(
    distance ~ age * Sex,
    data = nlme::Orthodont, random = ~1
  )
  table <- anova(model)
  result <- tidy_stats(table)
  terms <- find_group(result, "Terms")

  expect_equal(result$method, "ANOVA")
  expect_equal(group_names_of(terms), rownames(table))
  expect_anova_table(terms, table, term_columns)

  # Test of a specific term
  table <- anova(model, Terms = "Sex")
  terms <- find_group(tidy_stats(table), "Terms")
  expect_equal(group_names_of(terms), "Sex")
  expect_anova_table(terms, table, term_columns)

  # Test of a linear combination
  table <- anova(model, L = c("age" = 1, "age:SexFemale" = 0.5))
  terms <- find_group(tidy_stats(table), "Terms")
  expect_equal(group_names_of(terms), "Linear combination(s)")
  expect_anova_table(terms, table, term_columns)
})

test_that("nlme anova of gls terms works", {
  skip_if_not_installed("nlme")

  model <- nlme::gls(distance ~ age * Sex, data = nlme::Orthodont)
  residual_df <- nrow(nlme::Orthodont) - length(coef(model))

  # The denominator degrees of freedom are not in the table
  table <- anova(model)
  expect_null(table$denDF)
  terms <- find_group(tidy_stats(table), "Terms")
  expect_equal(group_names_of(terms), rownames(table))
  expect_anova_table(terms, table, term_columns[-2])
  for (group in terms$groups) {
    expect_equal(find_value(group, "df denominator"), residual_df)
  }

  table <- anova(model, Terms = "Sex")
  terms <- find_group(tidy_stats(table), "Terms")
  expect_equal(group_names_of(terms), "Sex")
  expect_equal(find_value(terms$groups[[1]], "df denominator"), residual_df)
})

test_that("nlme anova of models works", {
  skip_if_not_installed("nlme")

  model1 <- nlme::lme(
    distance ~ age,
    data = nlme::Orthodont, random = ~ age | Subject
  )
  model2 <- nlme::lme(
    distance ~ age,
    data = nlme::Orthodont, random = nlme::pdDiag(~age)
  )
  model3 <- nlme::gls(distance ~ age, data = nlme::Orthodont)

  table <- anova(model1, model2, model3)
  models <- find_group(tidy_stats(table), "Models")
  expect_equal(group_names_of(models), c("model1", "model2", "model3"))
  expect_anova_table(models, table, c(model_columns, test_columns))

  table <- anova(model1, model2, test = FALSE)
  models <- find_group(tidy_stats(table), "Models")
  expect_anova_table(models, table, model_columns)
  expect_null(find_value(models$groups[[2]], "p"))
})
