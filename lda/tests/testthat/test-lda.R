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
  expect_error(mod$predict(X[, 1:3]), "missing variables")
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
# Comparison with MASS::LDA
# ---------------------------------------------------------------
test_that("results match MASS::LDA", {
  skip_if_not_installed("MASS")

  mod <- LDA$new()
  mod$fit(X, y)
  ref <- MASS::LDA(Species ~ ., data = iris)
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
