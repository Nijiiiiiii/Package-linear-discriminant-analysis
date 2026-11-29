#' Linear Discriminant Analysis
#'
#' @description
#' R6 class implementing a linear discriminant analysis (LDA), with optional
#' forward or backward variable selection based on Wilks' lambda.
#'
#' @examples
#' mod <- LDA$new(variable_selection = "forward", alpha = 0.001)
#' mod$fit(iris[1:4],iris$Species)
#' mod$variables_
#'
#' print(mod)
#' summary(mod)
#' mod$coef_
#' mod$covariance_
#'
#' mod$predict(iris[1:4])
#' mod$predict_proba(iris[1:4])
#'
#' mod$plot("confusion_matrix", iris[, 1:4], iris$Species)
#' mod$score(iris[, 1:4], iris$Species, metric = "accuracy")
#' mod$score(iris[, 1:4], iris$Species, metric = "error_rate")
#' mod$score(iris[, 1:4], iris$Species, metric = "precision")
#' mod$score(iris[, 1:4], iris$Species, metric = "recall")
#' mod$score(iris[, 1:4], iris$Species, metric = "f1")
#' mod$interpret(sort = TRUE)
#' mod$plot("coefficients")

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
                      variables_input = NA,      # Original variables kept
                      variables_num = NA,        # Numeric ones
                      variables_levels = NA,     # Levels of each qualitative variable
                      variables_reference = NA,  # Removed level of each qualitative variable
                      variables_dropped = NA,    # Constant qualitative variables removed
                      variables_origin = NA,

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

                        if (is.null(colnames(X)) || anyDuplicated(colnames(X))) {
                          stop("'X' must have unique column names.", call. = FALSE)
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
                        Xe <- self$encoding_transform(X)
                        return(Xe[, private$variables, drop = FALSE])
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
                      #'   (\code{"OHE"} or \code{"DISQUAL"}).
                      #' @param alpha Significance level of the partial F test used for
                      #'   variable selection.
                      #' @return A new \code{lda} object.
                      initialize = function(variable_selection = NA, encoding = "OHE", alpha = 0.05) {
                        encoding <- match.arg(encoding, c("OHE", "DISQUAL"))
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
                      #' @param reference Optional named list giving the reference level (the level
                      #'   removed by the encoding) of qualitative variables, for example
                      #'   \code{list(type = "flat")}. By default the first level is used.
                      #' @return The object itself (invisibly), so calls can be chained.
                      fit = function(X,y, reference = NULL) {
                        # Verifications part
                        private$check_data(X, y)

                        y <- droplevels(y)
                        private$all_variables <- colnames(X)

                        #Encoding categorial variables part
                        X <- self$encoding_fittransform(X, reference)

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
                      #' Plot diagnostic and interpretation visualizations of the fitted LDA model.
                      #'
                      #' Four types of plots are available:
                      #' - \code{"confusion_matrix"}: Displays the confusion matrix comparing
                      #'   actual and predicted classes. Requires \code{y}.
                      #' - \code{"probability"}: Displays a heatmap of the posterior probabilities
                      #'   for each observation and class.
                      #' - \code{"confidence"}: Displays the maximum posterior probability
                      #'   for each observation, representing prediction confidence.
                      #' - \code{"coefficients"}: Displays the standardized discriminant
                      #'   coefficients as horizontal bar plots, with a separate panel
                      #'   for each class. Positive and negative contributions are
                      #'   distinguished by color.
                      #'
                      #' @param type Type of plot. Must be one of
                      #'   \code{"confusion_matrix"}, \code{"probability"},
                      #'   \code{"confidence"} or \code{"coefficients"}.
                      #'   Defaults to \code{"confusion_matrix"}.
                      #' @param X A data.frame or matrix of explanatory variables.
                      #'   Required for \code{"confusion_matrix"}, \code{"probability"}
                      #'   and \code{"confidence"}. Not required for \code{"coefficients"}.
                      #' @param y A factor containing the true class labels of each observation.
                      #'   Only required for \code{"confusion_matrix"}.
                      #'
                      #' @return A \code{ggplot} object representing the requested visualization.

                     
                      plot = function(
                        type = c("confusion_matrix", "probability", "confidence", "coefficients"),
                        X = NULL,
                        y = NULL
                      ) {
                      
                        type <- match.arg(type)
                      
                        # Confusion matrix
                        if (type == "confusion_matrix") {
                      
                          if (is.null(y)) {
                            stop("y is required for the confusion matrix.")
                          }
                      
                          private$check_data(X, y, TRUE)
                      
                          cm_df <- as.data.frame(
                            table(
                              Actual = y,
                              Predicted = self$predict(X)
                            )
                          )
                      
                          return(
                            ggplot2::ggplot(
                              cm_df,
                              ggplot2::aes(
                                x = .data$Predicted,
                                y = .data$Actual,
                                fill = .data$Freq
                              )
                            ) +
                              ggplot2::geom_tile(color = "white") +
                              ggplot2::geom_text(
                                ggplot2::aes(label = .data$Freq),
                                size = 5
                              ) +
                              ggplot2::labs(
                                title = "Confusion Matrix",
                                x = "Predicted class",
                                y = "Actual class",
                                fill = "Count"
                              ) +
                              ggplot2::theme_minimal()
                          )
                        }
                      
                        # Discriminant coefficients
                        if (type == "coefficients") {
                      
                          # Retrieve standardized coefficients
                          interpretation <- self$interpret()
                      
                          # Build the coefficient plot
                          return(
                            ggplot2::ggplot(
                              interpretation,
                              ggplot2::aes(
                                x = .data$Variable,
                                y = .data$Standardized_Coefficient,
                                fill = .data$Direction
                              )
                            ) +
                              ggplot2::geom_col(width = 0.7) +
                              ggplot2::geom_hline(
                                yintercept = 0,
                                color = "black",
                                linewidth = 0.4
                              ) +
                              ggplot2::coord_flip() +
                              ggplot2::facet_wrap(
                                ~ Class,
                                scales = "free_y"
                              ) +
                              ggplot2::scale_fill_manual(
                                values = c(
                                  "Positive" = "#4389C7",
                                  "Negative" = "#D97777",
                                  "Neutral" = "grey70"
                                )
                              ) +
                              ggplot2::labs(
                                title = "Standardized Discriminant Coefficients",
                                x = "Variables",
                                y = "Standardized Coefficient",
                                fill = "Direction"
                              ) +
                              ggplot2::theme_minimal() +
                              ggplot2::theme(
                                plot.title = ggplot2::element_text(
                                  hjust = 0.5,
                                  face = "bold"
                                ),
                                legend.position = "bottom"
                              )
                          )
                        }
                      
                        # Check input data for probability and confidence plots
                        if (is.null(X)) {
                          stop("X is required for this plot type.")
                        }
                      
                        # Posterior probabilities (K x n matrix)
                        probabilities <- self$predict_proba(X)
                      
                        n <- ncol(probabilities)
                        K <- nrow(probabilities)
                      
                        # Heatmap of the probabilities
                        if (type == "probability") {
                      
                          prob_long <- data.frame(
                            Observation = rep(seq_len(n), times = K),
                            Class = factor(
                              rep(rownames(probabilities), each = n),
                              levels = rownames(probabilities)
                            ),
                            Probability = as.vector(t(probabilities))
                          )
                      
                          return(
                            ggplot2::ggplot(
                              prob_long,
                              ggplot2::aes(
                                x = .data$Class,
                                y = .data$Observation,
                                fill = .data$Probability
                              )
                            ) +
                              ggplot2::geom_tile(color = "white") +
                              ggplot2::geom_text(
                                ggplot2::aes(
                                  label = round(.data$Probability, 3)
                                )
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
                          Predicted = factor(
                            rownames(probabilities)[
                              apply(probabilities, 2, which.max)
                            ],
                            levels = rownames(probabilities)
                          ),
                          Confidence = apply(probabilities, 2, max)
                        )
                      
                        return(
                          ggplot2::ggplot(
                            confidence_df,
                            ggplot2::aes(
                              x = .data$Observation,
                              y = .data$Confidence,
                              fill = .data$Predicted
                            )
                          ) +
                            ggplot2::geom_col() +
                            ggplot2::geom_text(
                              ggplot2::aes(
                                label = round(.data$Confidence, 3)
                              ),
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
                        )
                      },

                      
                      
                       #' @description
                      #' Evaluate the performance of the fitted LDA model using
                      #' different classification metrics.
                      #'
                      #' @param X A matrix or data.frame containing the observations
                      #' to evaluate.
                      #' @param y A factor containing the true class labels.
                      #' @param metric The evaluation metric to compute.
                      #' Must be one of "accuracy", "error_rate", "precision",
                      #' "recall" or "f1". Defaults to "accuracy".
                      #'
                      #' @return A numeric value between 0 and 1 representing
                      #' the requested performance metric.
                      #'
                      #' @examples
                      #' model$score(X_test, y_test)
                      #' model$score(X_test, y_test, metric = "f1")
                      score = function(X, y, metric = c("accuracy",
                                                "error_rate",
                                                "precision",
                                                "recall",
                                                "f1")) {
              
                          # 1. Vérification de la métrique demandée
                          metric <- match.arg(metric)
              
                          # 2. Vérification des données
                          private$check_data(X, y, skip_unique_y = TRUE)
              
                          # 3. Prédiction
                          # Cette étape vérifie également que le modèle est entraîné
                          predictions <- self$predict(X)
              
                          # 4. Vérification des classes
                          unknown_classes <- setdiff(
                          unique(as.character(y)),
                          as.character(private$classes)
                      )
              
                          if (length(unknown_classes) > 0) {
                          stop(
                          "y contains classes that were not present during model training: ",
                          paste(unknown_classes, collapse = ", "),
                          call. = FALSE
                          )
                          }
              
                              # 5. Construction de la matrice de confusion
                              confusion <- table(
                              Actual = factor(as.character(y),
                                          levels = private$classes),
                          Predicted = factor(as.character(predictions),
                                             levels = private$classes)
                        )
                      
                        # 6. Accuracy et Error rate
                        accuracy <- sum(diag(confusion)) / sum(confusion)
                      
                        if (metric == "accuracy") {
                          return(unname(accuracy))
                        }
                      
                        if (metric == "error_rate") {
                          return(unname(1 - accuracy))
                        }
                      
                        # 7. Calcul des métriques par classe
                        TP <- diag(confusion)
                        actual_totals <- rowSums(confusion)
                        predicted_totals <- colSums(confusion)
                      
                        # Precision
                        precision <- numeric(length(TP))
                        valid_precision <- predicted_totals > 0
                      
                        precision[valid_precision] <-
                          TP[valid_precision] / predicted_totals[valid_precision]
                      
                        # Recall
                        recall <- numeric(length(TP))
                        valid_recall <- actual_totals > 0
                      
                        recall[valid_recall] <-
                          TP[valid_recall] / actual_totals[valid_recall]
                      
                        # F1-score
                        f1 <- numeric(length(TP))
                        valid_f1 <- (precision + recall) > 0
                      
                        f1[valid_f1] <-
                          2 * precision[valid_f1] * recall[valid_f1] /
                          (precision[valid_f1] + recall[valid_f1])
                      
                        # 8. Macro averaging
                        # On considère les classes réellement présentes dans y
                        if (metric == "precision") {
                          return(unname(mean(precision[valid_recall])))
                        }
                      
                        if (metric == "recall") {
                          return(unname(mean(recall[valid_recall])))
                        }
                      
                        if (metric == "f1") {
                          return(unname(mean(f1[valid_recall])))
                        }
                      },
                      
                      
                      #' @description
                      #' Interpret the fitted LDA model by displaying the
                      #' discriminant coefficients of each variable for each class.
                      #' Both raw and standardized coefficients are returned.
                      #'
                      #' Standardized coefficients are computed using the pooled
                      #' within-class standard deviation of each variable.
                      #'
                      #' @param sort Whether to sort the results by the absolute
                      #' standardized coefficient in decreasing order.
                      #' Defaults to FALSE.
                      #' @return A data.frame containing the variable names, classes,
                      #' raw coefficients, standardized coefficients and contribution
                      #' directions.
                      #'
                      #' @examples
                      #' model$interpret()
                      interpret = function(sort = FALSE) {

                        # 1. Check whether the model has been fitted
                        if (is.null(private$coef) ||
                            is.null(private$covariance) ||
                            is.null(private$classes) ||
                            is.null(private$variables)) {
                          stop(
                            "The model must be fitted before interpreting it.",
                            call. = FALSE
                          )
                        }

                        # 2. Retrieve coefficients and variable names
                        coefficients <- private$coef

                        # Ensure consistent matrix dimensions and names
                        rownames(coefficients) <- private$classes
                        colnames(coefficients) <- private$variables

                        # 3. Compute pooled within-class standard deviations
                        pooled_sd <- sqrt(diag(private$covariance))
                        names(pooled_sd) <- private$variables

                        # 4. Compute standardized coefficients
                        standardized_coef <- sweep(
                          coefficients,
                          2,
                          pooled_sd,
                          "*"
                        )

                        # 5. Build the interpretation table
                        result <- data.frame(
                          Class = rep(private$classes,
                                      times = length(private$variables)),
                          Variable = rep(private$variables,
                                         each = length(private$classes)),
                          Coefficient = as.vector(coefficients),
                          Standardized_Coefficient =
                            as.vector(standardized_coef),
                          Direction = ifelse(
                            as.vector(coefficients) > 0,
                            "Positive",
                            ifelse(
                              as.vector(coefficients) < 0,
                              "Negative",
                              "Neutral"
                            )
                          ),
                          stringsAsFactors = FALSE
                        )

                        # 6. Optional sorting by standardized coefficient magnitude
                        if (sort) {
                          result <- result[
                            order(
                              result$Class,
                              -abs(result$Standardized_Coefficient)
                            ),
                          ]
                        }

                        return(result)
                      },


                      
                      
                      
                      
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
                      },

                      #' @description
                      #' Learn the encoding of the qualitative variables (levels and reference
                      #' levels). Called by \code{fit}.
                      #' @param X A data.frame or matrix of explanatory variables.
                      #' @param reference Optional named list giving the reference level of
                      #'   qualitative variables, for example \code{list(type = "flat")}.
                      #' @return \code{NULL}, invisibly.
                      encoding_fit = function(X, reference = NULL) {
                        method <- match.arg(private$encoding_method, c("OHE", "DISQUAL"))
                        if (method == "DISQUAL") {
                          stop("Encoding 'DISQUAL' is not implemented yet. Please use 'OHE'.",
                               call. = FALSE)
                        }

                        private$check_data(X)
                        if (is.matrix(X)) X <- as.data.frame(X)

                        # A column is qualitative if it is not numeric
                        is_quali <- vapply(X, function(col) !is.numeric(col), logical(1))

                        levels_list <- list()      # levels of each qualitative variable
                        reference_list <- list()   # level removed for each qualitative variable
                        dropped <- character(0)    # constant qualitative variables

                        for (v in names(X)[is_quali]) {
                          f <- as.factor(X[[v]])
                          lv <- levels(droplevels(f))

                          # Only one level: useless, and it breaks the matrix
                          if (length(lv) < 2) {
                            dropped <- c(dropped, v)
                            next
                          }

                          # Reference level: given by the user, or the first one
                          ref <- if (!is.null(reference[[v]])) as.character(reference[[v]]) else lv[1]
                          if (!ref %in% lv) {
                            stop(sprintf("Reference level '%s' not found in variable '%s'.", ref, v),
                                 call. = FALSE)
                          }

                          levels_list[[v]] <- lv
                          reference_list[[v]] <- ref
                        }

                        if (length(dropped) > 0) {
                          warning("Constant qualitative variable(s) removed: ",
                                  paste(dropped, collapse = ", "), call. = FALSE)
                        }

                        # Save everything needed to redo the same encoding later
                        kept_vars <- setdiff(names(X), dropped)
                        private$variables_input <- kept_vars                       # original variables kept
                        private$variables_num <- kept_vars[!kept_vars %in% names(levels_list)]
                        private$variables_levels <- levels_list
                        private$variables_reference <- reference_list
                        private$variables_dropped <- dropped

                        # All encoded columns (before variable selection)
                        private$all_variables <- colnames(self$encoding_transform(X))

                        # Original variable of each encoded column
                        private$variables_origin <- self$encoding_origin()

                        invisible(NULL)
                      },

                      #' @description
                      #' Apply the encoding learned by \code{fit} to new data.
                      #' @param X A data.frame or matrix with the same variables as in \code{fit}.
                      #' @return A numeric matrix with one column per numeric variable and one
                      #'   0/1 column per non-reference level of each qualitative variable.
                      encoding_transform = function(X) {
                        if (is.matrix(X)) X <- as.data.frame(X)
                        if (!is.data.frame(X)) {
                          stop("'X' must be a data frame or a matrix.", call. = FALSE)
                        }
                        if (anyNA(private$variables_input)) {
                          stop("The encoding has not been learned yet: call fit() first.", call. = FALSE)
                        }

                        # Every variable from fit() must be present
                        missing_cols <- setdiff(private$variables_input, names(X))
                        if (length(missing_cols) > 0) {
                          stop("Missing variable(s) in the data: ",
                               paste(missing_cols, collapse = ", "), call. = FALSE)
                        }

                        n <- nrow(X)
                        blocks <- list()

                        for (v in private$variables_input) {
                          col <- X[[v]]

                          if (v %in% private$variables_num) {
                            # Numeric: keep it, just check the type
                            if (!is.numeric(col)) {
                              stop(sprintf("Variable '%s' must be numeric (it was numeric in fit()).",
                                           v), call. = FALSE)
                            }
                            m <- matrix(as.numeric(col), ncol = 1, dimnames = list(NULL, v))

                          } else {
                            # Qualitative: one 0/1 column per level, except the reference
                            col <- as.character(col)
                            if (anyNA(col)) {
                              stop(sprintf("Variable '%s' contains missing values.", v), call. = FALSE)
                            }

                            lv <- private$variables_levels[[v]]

                            # A new level cannot be encoded
                            new_levels <- setdiff(unique(col), lv)
                            if (length(new_levels) > 0) {
                              stop(sprintf("Variable '%s' has unknown level(s): %s. Known levels: %s.",
                                           v, paste(new_levels, collapse = ", "),
                                           paste(lv, collapse = ", ")),
                                   call. = FALSE)
                            }

                            kept_levels <- setdiff(lv, private$variables_reference[[v]])
                            m <- vapply(kept_levels, function(l) as.numeric(col == l), numeric(n))
                            m <- matrix(m, nrow = n,
                                        dimnames = list(NULL, paste0(v, "_", kept_levels)))
                          }

                          blocks[[v]] <- m
                        }

                        # Glue all the columns together
                        out <- do.call(cbind, unname(blocks))
                        if (is.null(out)) out <- matrix(numeric(0), nrow = n, ncol = 0)
                        rownames(out) <- rownames(X)
                        out
                      },

                      #' @description
                      #' Learn the encoding and apply it to the training data.
                      #' @param X A data.frame or matrix of explanatory variables.
                      #' @param reference Optional named list of reference levels (see
                      #'   \code{encoding_fit}).
                      #' @return A numeric matrix of encoded variables.
                      encoding_fittransform = function(X, reference = NULL) {
                        self$encoding_fit(X, reference)
                        return (self$encoding_transform(X))
                      },

                      #' @description
                      #' Give the original variable of each encoded column.
                      #' @return A named character vector: the names are the encoded columns,
                      #'   the values are the original variables.
                      encoding_origin = function() {
                        origin <- character(0)
                        for (v in private$variables_input) {
                          if (v %in% private$variables_num) {
                            origin[v] <- v
                          } else {
                            kept_levels <- setdiff(private$variables_levels[[v]],
                                                   private$variables_reference[[v]])
                            origin[paste0(v, "_", kept_levels)] <- v
                          }
                        }
                        return (origin)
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

                     #'@field variables_ variables of the model
                     variables_ = function() return(private$variables),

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

# mod <- LDA$new(variable_selection = "forward", alpha = 0.001)
# mod$fit(iris[1:4],iris$Species)
# mod$score

# #mod$variables_
# #'
# #print(mod)
# #summary(mod)
# #mod$coef_
# #mod$covariance_
# #'
# mod$predict(iris[1:4])
# mod$predict_proba(iris[1:4])
# #'
# mod$plot("confusion_matrix", iris[, 1:4], iris$Species)

# mod$interpret(sort = TRUE)

# mod$plot("coefficients")



