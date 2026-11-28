#' Linear Discriminant Analysis
#'
#' @description
#' R6 class implementing a linear discriminant analysis (LDA), with optional
#' forward or backward variable selection based on Wilks' lambda.
#'
#' @examples
#' mod <- lda$new()
#' mod$fit(iris[, 1:4], iris$Species)
#' mod$predict(iris[, 1:4])
#' mod$plot("confusion_matrix", iris[, 1:4], iris$Species)
#' mod$plot("confidence", iris[, 1:4])
#' print(mod)
#' summary(mod)
#'
#' @importFrom R6 R6Class
#' @importFrom stats cov pf aggregate
#' @importFrom ggplot2 .data
#' @export
#'

LDA <- R6::R6Class(classname = "LDA",
                    private = list(
                      #attribut
                      alpha = NA,
                      coef = NA, #Matrice des coefficients
                      intercept = NA, #Intercept
                      covariance = NA, #Matrice de covariance
                      inv_covariance = NA, #Inverse de la matrice de covariance
                      selection_method = NA, #Paramètre lié à la sélection de variable [NULL, "forward", "backward","stepwise"]
                      encoding_method = NA,
                      classes = NA,
                      variables = NA,
                      all_variables = NA,

                      #methode
                      encoding = NA, #Fonction d'encodage
                      d = NA,

                      check_data = function(X, y = NULL, skip_unique_y = FALSE) {
                        # Vérifications de X
                        if (!is.data.frame(X) && !is.matrix(X)) {
                          stop("X must be a matrix or a data.frame.")
                        }

                        if (nrow(X) == 0) {
                          stop("X must contain at least one observation.")
                        }

                        if (ncol(X) == 0) {
                          stop("X must contain at least one variable.")
                        }

                        if (anyNA(X)) {
                          stop("X contains missing values.")
                        }

                        # Vérifications de y si fourni
                        if (!is.null(y)) {

                          if (!is.factor(y)) {
                            stop("y must be a factor (please use as.factor(y)).")
                          }

                          if (anyNA(y)) {
                            stop("y contains missing values.")
                          }

                          if (length(y) != nrow(X)) {
                            stop("X and y must have the same number of observations.")
                          }

                          if (!skip_unique_y) {
                            if (nlevels(droplevels(y)) < 2) {
                              stop("y must contain at least two classes.")
                            }
                          }
                        }
                      },

                      check_predict = function(X) {
                        # Is the model existing ?
                        if (!is.matrix(private$coef) ||
                            anyNA(private$coef) ||
                            anyNA(private$intercept)) {
                          stop("The model must be fitted before prediction.")
                        }

                        # Some verification on the data
                        private$check_data(X)

                        # Is the variables OK
                        missing_vars <- setdiff(private$variables, colnames(X))
                        if (length(missing_vars) > 0) {
                          stop("X is missing variables: ", paste(missing_vars, collapse = ", "))
                        }
                        as.matrix(X[, private$variables, drop = FALSE])
                      },

                      #Some stuff
                      lambda_wilks = function(X,y,var) {
                        # Données uniquement sur variable select
                        Xs <- as.matrix(X[, var])

                        n <- dim(Xs)[1]
                        K <- nlevels(y)
                        n_k <- table(y)

                        # Matrices de variance covariance total
                        V_b <- ((n - 1)/n) * cov(Xs)

                        # Matrices de variance covariance intra-classe
                        V_k <- by(as.matrix(Xs),list(y),cov)
                        W <- 1/(n-K) * Reduce("+",lapply(levels(y),function(k){(n_k[k]-1)*V_k[[k]]}))
                        W_b <- as.matrix(((n-K)/n) * W)

                        return(det(W_b) / det(V_b))
                      },

                      forward_selection = function(X,y, alpha) {
                        p <- dim(X)[2]
                        n <- dim(X)[1]
                        K <- nlevels(y)

                        selected <- character(0)
                        candidates <- colnames(X)
                        lambda_cur <- 1   # Lambda of the empty model
                        df1 <- K - 1

                        repeat {
                          if (length(candidates) == 0) break

                          q <- length(selected)
                          df2 <- n - K - q

                          if (df2 <= 0) break   # not enough degrees of freedom


                          lambdas <- sapply(candidates, function(j) {
                            private$lambda_wilks(X,y,c(selected, j))
                          })

                          # Partial F statistic and p-value
                          F_stat <- (df2 / df1) * ((lambda_cur/lambdas) - 1)
                          pvals <- pf(F_stat, df1, df2, lower.tail = FALSE)

                          best <- which.max(F_stat)
                          if (pvals[best] > alpha) break   # best candidate not significant: stop

                          # Add the best variable to the model
                          selected <- c(selected, candidates[best])
                          lambda_cur <- lambdas[[best]]
                          candidates <- candidates[-best]
                        }

                        return(selected)
                      },

                      backward_selection = function(X,y, alpha) {
                        p <- dim(X)[2]
                        n <- dim(X)[1]
                        K <- nlevels(y)

                        selected <- colnames(X)
                        lambda_cur <- private$lambda_wilks(X,y,selected)
                        df1 <- K - 1

                        repeat {
                          if (length(selected) == 1) break

                          q <- length(selected)
                          df2 <- n - K - q + 1

                          if (df2 <= 0) break   # not enough degrees of freedom


                          lambdas <- sapply(selected, function(j) private$lambda_wilks(X,y,setdiff(selected, j)))

                          # Partial F statistic and p-value
                          F_stat <- (df2 / df1) * ((lambdas/lambda_cur) - 1)
                          pvals <- pf(F_stat, df1, df2, lower.tail = FALSE)

                          worst <- which.min(F_stat)
                          if (pvals[worst] <= alpha) break   # best candidate not significant: stop

                          # Add the best variable to the model
                          selected <- setdiff(selected, names(worst))
                          lambda_cur <- private$lambda_wilks(X,y,selected)
                        }

                        return(selected)
                      }
                    ),

                    public = list(
                      #initialize
                      #' @description
                      #' Create a new lda object.
                      #' @param variable_selection Variable selection method: \code{NA} (none),
                      #'   \code{"forward"} or \code{"backward"}.
                      #' @param encoding Encoding method for categorical variables
                      #'   (\code{"OHE"} or \code{"DISCRIM"}).
                      #' @param alpha Significance level of the partial F test used for
                      #'   variable selection.
                      #' @return A new \code{lda} object.
                      initialize = function(variable_selection = NA, encoding = "OHE", alpha = 0.05) {
                        if (!is.na(variable_selection) &&
                            !variable_selection %in% c("forward", "backward")) {
                          stop("variable_selection must be NA, 'forward' or 'backward'.")
                        }
                        private$selection_method <- variable_selection
                        private$encoding_method <- encoding
                        private$alpha <- alpha
                      },

                      #' @description
                      #' Fit the model.
                      #' @param X A data.frame or matrix of explanatory variables.
                      #' @param y A factor with the class of each observation.
                      #' @return The object itself (invisibly), so calls can be chained.
                      fit = function(X,y) {
                        # Verifications part
                        private$check_data(X, y)

                        y <- droplevels(y)
                        X <- as.matrix(X)
                        private$all_variables <- colnames(X)

                        #Encoding categorial variables part
                        #X <- private$encoding(X)

                        # Variables selections parts
                        if (!is.na(private$selection_method)) {
                          var <- self$variable_selection(X,y, method = private$selection_method, alpha = private$alpha)
                          if (length(var) == 0) stop("Variable selection kept no variable.")
                          X <- as.matrix(X[,var])
                        }

                        # Fit part
                        # Number of observations
                        n <- dim(X)[1]
                        # Number of variables
                        p <- dim(X)[2]
                        # Number of factors
                        K <- nlevels(y)
                        # Number of individus / factors
                        n_k <- table(y)
                        # Prob of each factor (prior probabilities)
                        pi_k <- as.numeric(n_k) / n
                        # Avreage of each variable / factor
                        xb_k = as.matrix(aggregate(X, list(y), FUN=mean)[,2:(p+1)])

                        # Conditional covariance matrices
                        V_k <- by(as.matrix(X),list(y),cov)
                        # Intra-class covariance matrix
                        W <- 1/(n-K) * Reduce("+",lapply(levels(y),function(k){(n_k[[k]]-1)*V_k[[k]]}))
                        iW <- solve(W)

                        # Model coefficient
                        coef <- xb_k %*% iW
                        rownames(coef) <- levels(y)
                        colnames(coef) <- colnames(X)

                        # Model intercept
                        private$intercept <- as.numeric(log(pi_k)-0.5*diag(xb_k %*% iW %*% t(xb_k)))
                        private$classes  <- levels(y)
                        private$variables <- colnames(X)
                        private$coef <- coef
                        private$covariance <- W
                        private$inv_covariance <- iW

                        # Linear ranking functions
                        private$d <- function(X) {
                          X <- as.matrix(X)
                          nintercept <-  matrix(private$intercept, ncol = nrow(X), nrow = length(private$intercept))
                          return (nintercept + private$coef %*% t(X))
                        }

                        invisible(self)

                      },

                      #' @description
                      #' Predict the class of new observations.
                      #' @param X A data.frame or matrix of explanatory variables.
                      #' @return A factor with the predicted class of each observation in X.
                      predict = function(X){
                        X <- private$check_predict(X)

                        score <- private$d(X)

                        idx <- apply(score, 2, which.max)

                        return (factor(private$classes[idx], levels = private$classes))
                      },


                      #' @description
                      #' Predict the posterior probabilities of belonging to each class.
                      #' @param X A data.frame or matrix of explanatory variables.
                      #' @return A K x n matrix of probabilities (one row per class, one column
                      #'   per observation); each column sums to 1.
                      predict_proba = function(X) {
                        X <- private$check_predict(X)

                        # Calculations of the proba
                        probs <- apply(private$d(X), 2, function(col) exp(col) / sum(exp(col)))
                        rownames(probs) <- private$classes

                        return(probs)
                      },

                      #' @description
                      #' Select variables with Wilks' lambda and a partial F test.
                      #' @param X A matrix of explanatory variables.
                      #' @param y A factor with the class of each observation.
                      #' @param alpha Significance level of the partial F test.
                      #' @param method Selection method: \code{"forward"} or \code{"backward"}.
                      #' @return A character vector with the names of the selected variables.
                      variable_selection = function(X,y, alpha, method) {
                        if (method == "forward") {
                          private$forward_selection(X,y, alpha)
                        } else if (method == "backward") {
                          private$backward_selection(X,y, alpha)
                        } else {
                          stop("The method must be forward or backward")
                        }
                      },

                      #' @description
                      #' Plot diagnostics of the model.
                      #' @param type Type of plot: \code{"confusion_matrix"} (needs \code{y}),
                      #'   \code{"probability"} (heatmap of the posterior probabilities) or
                      #'   \code{"confidence"} (maximum posterior probability of each observation).
                      #' @param X A data.frame or matrix of explanatory variables.
                      #' @param y A factor with the true class of each observation. Only
                      #'   required for the confusion matrix.
                      #' @return A \code{ggplot} object.
                      plot = function(type = c("confusion_matrix", "probability", "confidence"), X, y = NULL) {
                        type <- match.arg(type)

                        # Confusion matrix
                        if (type == "confusion_matrix") {
                          if (is.null(y)) stop("y is required for the confusion matrix.")
                          private$check_data(X, y, TRUE)

                          cm_df <- as.data.frame(table(Actual = y, Predicted = self$predict(X)))

                          return(
                            ggplot2::ggplot(
                              cm_df,
                              ggplot2::aes(x = .data$Predicted, y = .data$Actual, fill = .data$Freq)
                            ) +
                              ggplot2::geom_tile(color = "white") +
                              ggplot2::geom_text(ggplot2::aes(label = .data$Freq), size = 5) +
                              ggplot2::labs(
                                title = "Confusion Matrix",
                                x = "Predicted class",
                                y = "Actual class",
                                fill = "Count"
                              ) +
                              ggplot2::theme_minimal()
                          )
                        }

                        # Posterior probabilities (K x n matrix)
                        probabilities <- self$predict_proba(X)
                        n <- ncol(probabilities)
                        K <- nrow(probabilities)

                        # Heatmap of the probabilities
                        if (type == "probability") {
                          prob_long <- data.frame(
                            Observation = rep(seq_len(n), times = K),
                            Class = factor(rep(rownames(probabilities), each = n),
                                           levels = rownames(probabilities)),
                            Probability = as.vector(t(probabilities))
                          )

                          return(
                            ggplot2::ggplot(
                              prob_long,
                              ggplot2::aes(x = .data$Class, y = .data$Observation,
                                           fill = .data$Probability)
                            ) +
                              ggplot2::geom_tile(color = "white") +
                              ggplot2::geom_text(
                                ggplot2::aes(label = round(.data$Probability, 3))
                              ) +
                              ggplot2::labs(
                                title = "Predicted probabilities",
                                x = "Class",
                                y = "Observation",
                                fill = "Probability"
                              ) +
                              ggplot2::theme_minimal()
                          )
                        }

                        # Confidence of the predictions
                        confidence_df <- data.frame(
                          Observation = seq_len(n),
                          Predicted = factor(rownames(probabilities)[apply(probabilities, 2, which.max)],
                                             levels = rownames(probabilities)),
                          Confidence = apply(probabilities, 2, max)   # max over classes, per observation
                        )

                        ggplot2::ggplot(
                          confidence_df,
                          ggplot2::aes(x = .data$Observation, y = .data$Confidence,
                                       fill = .data$Predicted)
                        ) +
                          ggplot2::geom_col() +
                          ggplot2::geom_text(
                            ggplot2::aes(label = round(.data$Confidence, 3)),
                            vjust = -0.5
                          ) +
                          ggplot2::ylim(0, 1.1) +
                          ggplot2::labs(
                            title = "Prediction confidence",
                            x = "Observation",
                            y = "Maximum predicted probability",
                            fill = "Predicted class"
                          ) +
                          ggplot2::theme_minimal()
                      },

                      #score = function(X,y,metric="accuracy"){},

                      #' @description
                      #' Print the selected variables and the coefficient matrix.
                      #' @param ... Not used.
                      #' @return The object itself (invisibly).
                      print = function(...) {
                        if (!is.matrix(private$coef)) {
                          cat("Linear Discriminant Analysis (not fitted)\n")
                          return(invisible(self))
                        }

                        cat("Selected variables:", paste(private$variables, collapse = ", "), "\n\n")
                        cat("Coefficients:\n")
                        base::print(private$coef)   # was: print(private$coef)

                        invisible(self)
                      },

                      #' @description
                      #' Print a detailed summary of the fitted model: variables, prior
                      #' probabilities, class means, classification functions and pooled
                      #' covariance matrix.
                      #' @param digits Number of digits used for the display.
                      #' @param ... Not used.
                      #' @return A list with the displayed elements (invisibly).
                      summary = function(digits = 4, ...) {
                        if (!is.matrix(private$coef)) {
                          stop("The model must be fitted before calling summary().")
                        }

                        sel <- if (is.na(private$selection_method)) {
                          "none"
                        } else {
                          paste0(private$selection_method, " (alpha = ", private$alpha, ")")
                        }
                        removed <- setdiff(private$all_variables, private$variables)

                        # Class means and priors, recovered from the stored parameters
                        means <- private$coef %*% private$covariance
                        priors <- exp(private$intercept + 0.5 * rowSums(private$coef * means))
                        names(priors) <- private$classes
                        functions <- cbind(Intercept = private$intercept, private$coef)

                        cat("Linear Discriminant Analysis: summary\n")
                        cat("=====================================\n")
                        cat("Variable selection :", sel, "\n")
                        cat("Variables used     :", paste(private$variables, collapse = ", "), "\n")
                        if (length(removed) > 0) {
                          cat("Variables removed  :", paste(removed, collapse = ", "), "\n")
                        }

                        cat("\nPrior probabilities\n")
                        base::print(round(priors, digits))

                        cat("\nClass means\n")
                        base::print(round(means, digits))

                        cat("\nClassification functions (intercept and coefficients)\n")
                        base::print(round(functions, digits))
                        cat("A new observation is assigned to the class with the highest score:\n")
                        cat("  score = intercept + sum(coefficient * variable)\n")

                        cat("\nPooled within-class covariance matrix\n")
                        base::print(round(private$covariance, digits))

                        invisible(list(
                          selection_method = private$selection_method,
                          alpha = private$alpha,
                          variables_used = private$variables,
                          variables_removed = removed,
                          priors = priors,
                          means = means,
                          functions = functions,
                          covariance = private$covariance
                        ))
                      }
                    ),
                   #Getter
                   active = list(
                     #' @field coef_ Coefficient matrix of the discriminant functions
                     #'   (K x p, one row per class, one column per variable).
                     coef_ = function() return(private$coef),

                     #' @field intercept_ Numeric vector of the intercepts (one per class).
                     intercept_ = function() return(private$intercept),

                     #' @field covariance_ Pooled within-class covariance matrix (p x p).
                     covariance_ = function() return(private$covariance),

                     #'@field inv_covariance_ Inverse of the pooled within-class covariance
                     #'   matrix (p x p).
                     inv_covariance_ = function() return(private$inv_covariance),

                     #'@field parameters_ List with the parameters of the model:
                     #'   the variable selection method and the encoding method.
                     parameters_ = function() {
                       para <- list(selection_variable = private$selection_method,
                                    encoding = private$encoding_method,
                                    alpha = private$alpha)
                       return (para)
                     }
                   )
)
