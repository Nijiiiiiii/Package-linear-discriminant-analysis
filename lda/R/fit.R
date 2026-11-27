# Méthode public
#
# Paramètres en entré :
#   matrice X (dim(n,p)) -> qualitatif et/ou quantitatif
#   vecteur Y (dim(n)) -> qualitatif
#
# Calcule interne
#   fonction d
#   fonction de calcule de proba
#   coeficient
#   intercept
#
# Vérification
#   Selection variable
#   Encodage variable quali
#   Y en quali
#   X et Y pas de NA

# A rajouter dans obj en public :

iris <- iris
X <- iris[1:4]
Y <- iris$Species

fit <- function(X,y) {
  # Verifications part
  if (!is.factor(y)) {
    stop("y must be a factor (please use as.factor(y)).")
  }
  if (anyNA(y)) {
    stop("y contains missing values.")
  }
  if (anyNA(X)) {
    stop("X contains missing values.")
  }
  if (nrow(X) != length(y)) {
    stop("X and y must have the same number of observations.")
  }

  #Encoding categorial variables part
  X <- private$encoding(X)

  # Variables selections parts
  if (!is.na(private$select_variable)) {
    var <- private$variable_selection(X,y) #On récupère les variables sélectionnées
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
  # Prob of each factor
  pi_k <- n_k/n
  # Avreage of each variable / factor
  xb_k = as.matrix(aggregate(X, list(y), FUN=mean)[,2:(p+1)])

  # Conditional covariance matrices
  V_k <- by(as.matrix(X),list(y),cov)
  # Intra-class covariance matrix
  W <- 1/(n-K) * Reduce("+",lapply(levels(y),function(k){(n_k[k]-1)*V_k[[k]]}))
  iW <- solve(W)

  # Model coefficient
  coef <- xb_k %*% iW
  rownames(coef) <- levels(y)

  # Model intercept
  private$intercept <- log(pi_k)-0.5*diag(xb_k %*% iW %*% t(xb_k))
  private$coef <- coef
  private$class <- levels(y)
  private$variables <- colnames(X)
  private$covariance <- W

  # Linear ranking functions
  private$d <- function(X) {
    nintercept <-  matrix(private$intercept, ncol = dim(X)[1], nrow = length(private$intercept))
    return (nintercept + private$coef %*% t(X))
  }

  # Ranking probability function
  private$prob <- function(X) {
    p <- apply(d(X), 2, function(col) exp(col) / sum(exp(col)))
    return (p)
  }

}

# test_fit <- function(X,y) {
#   # Verifications part
#   if (!is.factor(y)) {
#     stop("y must be a factor (please use as.factor(y)).")
#   }
#   if (anyNA(y)) {
#     stop("y contains missing values.")
#   }
#   if (anyNA(X)) {
#     stop("X contains missing values.")
#   }
#   if (nrow(X) != length(y)) {
#     stop("X and y must have the same number of observations.")
#   }
#
#   #Encoding categorial variables part
#   #X <- private$encoding(X)
#
#   # Variables selections parts
#   #if (!is.na(private$select_variable)) {
#   #  return (private$variable_selection(X,y))
#   #}
#
#   # Fit part
#   # Number of observations
#   n <- dim(X)[1]
#   # Number of variables
#   p <- dim(X)[2]
#   # Number of factors
#   K <- nlevels(y)
#   # Number of individus / factors
#   n_k <- table(y)
#   # Prob of each factor
#   pi_k <- n_k/n
#   # Avreage of each variable / factor
#   xb_k = as.matrix(aggregate(X, list(y), FUN=mean)[,2:(p+1)])
#
#   # Conditional covariance matrices
#   V_k <- by(as.matrix(X),list(y),cov)
#   # Intra-class covariance matrix
#   W <- 1/(n-K) * Reduce("+",lapply(levels(y),function(k){(n_k[k]-1)*V_k[[k]]}))
#   iW <- solve(W)
#
#   # Model coefficient
#   coef <- xb_k %*% iW
#   rownames(coef) <- levels(y)
#
#   # Model intercept
#   intercept <- log(pi_k)-0.5*diag(xb_k %*% iW %*% t(xb_k))
#   coef <- coef
#   class <- levels(y)
#   variables <- colnames(X)
#
#   # Linear ranking functions
#   d <- function(X) {
#     nintercept <-  matrix(intercept, ncol = dim(X)[1], nrow = length(intercept))
#     return (nintercept + coef %*% t(X))
#   }
#
#   # Ranking probability function
#   prob <- function(X) {
#     p <- apply(d(X), 2, function(col) exp(col) / sum(exp(col)))
#     return (p)
#   }
#
# }
