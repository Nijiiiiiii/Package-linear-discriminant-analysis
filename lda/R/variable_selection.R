method="forward"

variable_selection <- function(X,y) {

}

alpha <- 0.05

forward_selection <- function(X,y) {
  lambda_wilks <- function(var) {
    # Données uniquement sur variable select
    Xs <- as.matrix(X[, var])

    # Matrices de variance covariance total
    V_b <- ((n - 1)/n) * cov(Xs)

    # Matrices de variance covariance intra-classe
    V_k <- by(as.matrix(Xs),list(y),cov)
    W <- 1/(n-K) * Reduce("+",lapply(levels(y),function(k){(n_k[k]-1)*V_k[[k]]}))
    W_b <- as.matrix(((n-K)/n) * W)

    return(det(W_b) / det(V_b))
  }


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


    lambdas <- sapply(candidates, function(j) lambda_wilks(c(selected, j)))

    # Partial F statistic and p-value
    F_stat <- (df2 / df1) * ((lambda_cur/lambdas) - 1)
    pvals <- pf(F_stat, df1, df2, lower.tail = FALSE)

    best <- which.max(F_stat)
    if (pvals[best] > 0.001) break   # best candidate not significant: stop

    # Add the best variable to the model
    selected <- c(selected, candidates[best])
    lambda_cur <- lambdas[best]
    candidates <- candidates[-best]
  }

  return(selected)
}


backward_selection <- function(X,y) {
  lambda_wilks <- function(var) {
    # Données uniquement sur variable select
    Xs <- as.matrix(X[, var])

    # Matrices de variance covariance total
    V_b <- ((n - 1)/n) * cov(Xs)

    # Matrices de variance covariance intra-classe
    V_k <- by(as.matrix(Xs),list(y),cov)
    W <- 1/(n-K) * Reduce("+",lapply(levels(y),function(k){(n_k[k]-1)*V_k[[k]]}))
    W_b <- as.matrix(((n-K)/n) * W)

    return(det(W_b) / det(V_b))
  }

  p <- dim(X)[2]
  n <- dim(X)[1]
  K <- nlevels(y)

  selected <- colnames(X)
  lambda_cur <- lambda_wilks(selected)
  df1 <- K - 1

  repeat {
    if (length(selected) == 1) break

    q <- length(selected)
    df2 <- n - K - q + 1

    if (df2 <= 0) break   # not enough degrees of freedom


    lambdas <- sapply(selected, function(j) lambda_wilks(setdiff(selected, j)))

    # Partial F statistic and p-value
    F_stat <- (df2 / df1) * ((lambdas/lambda_cur) - 1)
    pvals <- pf(F_stat, df1, df2, lower.tail = FALSE)

    worst <- which.min(F_stat)
    if (pvals[worst] <= 0.001) break   # best candidate not significant: stop

    # Add the best variable to the model
    selected <- setdiff(selected, names(worst))
    lambda_cur <- lambda_wilks(selected)
  }

  return(selected)
}
