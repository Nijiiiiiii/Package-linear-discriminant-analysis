# tests/testthat/test-LDA.R
# Unit tests for the LDA R6 class, using the iris dataset.

X <- iris[, 1:4]
y <- iris$Species

# ---------------------------------------------------------------
# Constructor
# ---------------------------------------------------------------
test_that("constructor stores parameters", {
  mod <- LDA$new(variable_selection = "forward", alpha = 0.01)
  expect_s3_class(mod, "LDA")
  expect_equal(mod$parameters_$selection_variable, "forward")
})

test_that("constructor rejects an unknown selection method", {
  expect_error(LDA$new(variable_selection = "random"))
})

# ---------------------------------------------------------------
# Input checks
# ---------------------------------------------------------------
test_that("fit rejects invalid inputs", {
  mod <- LDA$new()

  # y is not a factor
  expect_error(mod$fit(X, as.character(y)), "factor")

  # missing values in y
  y_na <- y
  y_na[1] <- NA
  expect_error(mod$fit(X, y_na), "missing")

  # missing values in X
  X_na <- X
  X_na[1, 1] <- NA
  expect_error(mod$fit(X_na, y), "missing")

  # different number of observations
  expect_error(mod$fit(X[1:100, ], y), "same number")

  # X is not a matrix / data.frame
  expect_error(mod$fit(1:150, y))
})

test_that("predict fails before fit", {
  mod <- LDA$new()
  expect_error(mod$predict(X), "fitted")
})

test_that("predict handles column order and detects missing variables", {
  mod <- LDA$new()
  mod$fit(X, y)

  # Reordered columns give the same predictions
  expect_equal(mod$predict(X[, c(2, 1, 3, 4)]), mod$predict(X))

  # A missing variable is an error
  expect_error(mod$predict(X[, 1:3]), "Missing variable")   # was "missing variables"
})

# ---------------------------------------------------------------
# Fit: shapes and names
# ---------------------------------------------------------------
test_that("fit returns the object invisibly and stores parameters", {
  mod <- LDA$new()
  expect_invisible(mod$fit(X, y))

  expect_equal(dim(mod$coef_), c(3, 4))
  expect_equal(rownames(mod$coef_), levels(y))
  expect_equal(colnames(mod$coef_), colnames(X))
  expect_length(mod$intercept_, 3)
  expect_equal(dim(mod$covariance_), c(4, 4))
  expect_equal(mod$covariance_ %*% mod$inv_covariance_,
               diag(4), ignore_attr = TRUE, tolerance = 1e-8)
})

# ---------------------------------------------------------------
# Predictions
# ---------------------------------------------------------------
test_that("predict returns a factor with the training levels", {
  mod <- LDA$new()
  mod$fit(X, y)
  pred <- mod$predict(X)

  expect_s3_class(pred, "factor")
  expect_length(pred, nrow(X))
  expect_equal(levels(pred), levels(y))
})

test_that("accuracy on iris is high", {
  mod <- LDA$new()
  mod$fit(X, y)
  expect_gt(mean(mod$predict(X) == y), 0.95)
})

test_that("predict works with a single observation", {
  mod <- LDA$new()
  mod$fit(X, y)
  pred <- mod$predict(X[1, , drop = FALSE])
  expect_length(pred, 1)
  expect_equal(as.character(pred), "setosa")
})

test_that("predict_proba returns valid probabilities (K x n)", {
  mod <- LDA$new()
  mod$fit(X, y)
  P <- mod$predict_proba(X)

  expect_equal(dim(P), c(3, nrow(X)))
  expect_equal(rownames(P), levels(y))
  expect_true(all(P >= 0 & P <= 1))
  expect_equal(colSums(P), rep(1, nrow(X)), ignore_attr = TRUE)
})

test_that("predicted class is the class of maximal probability", {
  mod <- LDA$new()
  mod$fit(X, y)
  P <- mod$predict_proba(X)
  from_proba <- factor(rownames(P)[apply(P, 2, which.max)], levels = levels(y))
  expect_equal(mod$predict(X), from_proba)
})

# ---------------------------------------------------------------
# Comparison with MASS::lda
# ---------------------------------------------------------------
test_that("results match MASS::lda", {
  skip_if_not_installed("MASS")

  mod <- LDA$new()
  mod$fit(X, y)
  ref <- MASS::lda(Species ~ ., data = iris)
  pred_ref <- predict(ref)

  expect_equal(mod$predict(X), pred_ref$class, ignore_attr = TRUE)
  expect_equal(t(mod$predict_proba(X)), unname(pred_ref$posterior),
               ignore_attr = TRUE, tolerance = 1e-6)
})

# ---------------------------------------------------------------
# Variable selection
# ---------------------------------------------------------------
test_that("variable_selection returns existing variable names", {
  mod <- LDA$new()
  Xm <- as.matrix(X)

  fwd <- mod$variable_selection(Xm, y, alpha = 0.05, method = "forward")
  bwd <- mod$variable_selection(Xm, y, alpha = 0.05, method = "backward")

  expect_type(fwd, "character")
  expect_type(bwd, "character")
  expect_true(all(fwd %in% colnames(X)))
  expect_true(all(bwd %in% colnames(X)))
  expect_gte(length(fwd), 1)
  expect_gte(length(bwd), 1)
})

test_that("variable_selection rejects an unknown method", {
  mod <- LDA$new()
  expect_error(mod$variable_selection(as.matrix(X), y, alpha = 0.05,
                                      method = "random"))
})

test_that("a more permissive alpha keeps at least as many variables (forward)", {
  mod <- LDA$new()
  Xm <- as.matrix(X)
  strict <- mod$variable_selection(Xm, y, alpha = 0.001, method = "forward")
  loose  <- mod$variable_selection(Xm, y, alpha = 0.20,  method = "forward")
  expect_gte(length(loose), length(strict))
})

test_that("a model fitted with selection only uses selected variables", {
  mod <- LDA$new(variable_selection = "forward", alpha = 0.05)
  mod$fit(X, y)

  vars <- colnames(mod$coef_)
  expect_true(all(vars %in% colnames(X)))

  pred <- mod$predict(X[, vars, drop = FALSE])
  expect_equal(levels(pred), levels(y))
  # The full set of variables is accepted too
  expect_equal(mod$predict(X), pred)
  expect_gt(mean(pred == y), 0.90)
})

# ---------------------------------------------------------------
# Unused factor levels
# ---------------------------------------------------------------
test_that("fit handles a factor with an unused level", {
  keep <- y != "setosa"
  mod <- LDA$new()
  mod$fit(X[keep, ], y[keep])   # y[keep] still has the level "setosa"

  expect_equal(nrow(mod$coef_), 2)
  expect_equal(rownames(mod$coef_), c("versicolor", "virginica"))
})

# ---------------------------------------------------------------
# Plot
# ---------------------------------------------------------------
test_that("plot returns ggplot objects", {
  skip_if_not_installed("ggplot2")
  mod <- LDA$new()
  mod$fit(X, y)
  expect_s3_class(mod$plot("confusion_matrix", X, y), "ggplot")
  expect_s3_class(mod$plot("probability", X[1:10, ]), "ggplot")
  expect_s3_class(mod$plot("confidence", X[1:10, ]), "ggplot")
  expect_error(mod$plot("confusion_matrix", X))   # y is missing
  expect_error(mod$plot("unknown", X))
})

# ---------------------------------------------------------------
# print
# ---------------------------------------------------------------
test_that("print works before and after fit", {
  mod <- LDA$new()
  expect_output(mod$print(), "not fitted")

  mod$fit(X, y)
  expect_output(mod$print(), "Selected variables")
  expect_output(mod$print(), "Coefficients")
  expect_output(mod$print(), "setosa")
})

test_that("print returns the object invisibly", {
  mod <- LDA$new()
  mod$fit(X, y)
  capture.output(res <- withVisible(mod$print()))
  expect_false(res$visible)
  expect_identical(res$value, mod)
})

test_that("print shows only the selected variables", {
  mod <- LDA$new(variable_selection = "forward", alpha = 0.05)
  mod$fit(X, y)
  out <- paste(capture.output(mod$print()), collapse = "\n")
  for (v in colnames(mod$coef_)) {
    expect_match(out, v, fixed = TRUE)
  }
})

# ---------------------------------------------------------------
# summary
# ---------------------------------------------------------------
test_that("summary fails before fit", {
  mod <- LDA$new()
  expect_error(mod$summary(), "fitted")
})

test_that("summary prints the expected sections", {
  mod <- LDA$new()
  mod$fit(X, y)
  expect_output(mod$summary(), "Prior probabilities")
  expect_output(mod$summary(), "Class means")
  expect_output(mod$summary(), "Classification functions")
  expect_output(mod$summary(), "Pooled within-class covariance matrix")
})

test_that("summary returns the displayed elements invisibly", {
  mod <- LDA$new()
  mod$fit(X, y)

  capture.output(res <- withVisible(mod$summary()))
  expect_false(res$visible)

  out <- res$value
  expect_type(out, "list")
  expect_equal(dim(out$means), c(3, 4))
  expect_equal(dim(out$functions), c(3, 5))          # intercept + 4 variables
  expect_equal(colnames(out$functions)[1], "Intercept")
  expect_equal(dim(out$covariance), c(4, 4))
})

test_that("summary recovers the class means", {
  mod <- LDA$new()
  mod$fit(X, y)
  capture.output(res <- mod$summary())

  for (k in levels(y)) {
    expect_equal(unname(res$means[k, ]),
                 unname(colMeans(X[y == k, ])),
                 tolerance = 1e-8)
  }
})

test_that("summary recovers the priors (balanced classes)", {
  mod <- LDA$new()
  mod$fit(X, y)
  capture.output(res <- mod$summary())

  expect_equal(names(res$priors), levels(y))
  expect_equal(unname(res$priors), rep(1/3, 3), tolerance = 1e-8)
})

test_that("summary recovers the priors (unbalanced classes)", {
  idx <- c(1:50, 51:80, 101:110)           # 50 / 30 / 10 observations
  mod <- LDA$new()
  mod$fit(X[idx, ], y[idx])
  capture.output(res <- mod$summary())

  expect_equal(unname(res$priors), c(50, 30, 10) / 90, tolerance = 1e-8)
})

test_that("summary reports used and removed variables", {
  mod <- LDA$new()
  mod$fit(X, y)
  capture.output(res <- mod$summary())
  expect_equal(res$variables_used, colnames(X))
  expect_length(res$variables_removed, 0)

  mod2 <- LDA$new(variable_selection = "forward", alpha = 0.001)
  mod2$fit(X, y)
  capture.output(res2 <- mod2$summary())
  expect_equal(res2$variables_used, colnames(mod2$coef_))
  expect_setequal(c(res2$variables_used, res2$variables_removed), colnames(X))
  expect_equal(res2$selection_method, "forward")
})

test_that("summary() works as an S3 method on an LDA object", {
  mod <- LDA$new()
  mod$fit(X, y)
  expect_output(summary(mod), "Classification functions")
})

test_that("qualitative variables are encoded (OHE)", {
  df <- data.frame(
    x1 = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12),
    type = rep(c("flat", "house", "villa"), 4)
  )
  yy <- factor(rep(c("a", "b"), each = 6))

  mod <- LDA$new()
  mod$fit(df, yy)
  expect_equal(colnames(mod$coef_), c("x1", "type_house", "type_villa"))
  expect_s3_class(mod$predict(df), "factor")

  # Unknown level
  df_new <- df
  df_new$type[1] <- "castle"
  expect_error(mod$predict(df_new), "unknown level")

  # Missing variable
  expect_error(mod$predict(df["x1"]), "Missing variable")
})

test_that("reference level can be chosen", {
  df <- data.frame(x1 = 1:12, type = rep(c("flat", "house", "villa"), 4))
  yy <- factor(rep(c("a", "b"), each = 6))
  mod <- LDA$new()
  mod$fit(df, yy, reference = list(type = "villa"))
  expect_equal(colnames(mod$coef_), c("x1", "type_flat", "type_house"))
})
