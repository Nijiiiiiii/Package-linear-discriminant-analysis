# Méthode interne : vérification des données

# X est obligatoire et fait l'objet des vérifications qui lui sont propres ;

# y est facultatif ;

# si y est fourni, on effectue également ses vérifications et celles de cohérence entre X et y ;

# si y n'est pas fourni, on ne réalise que les vérifications concernant X.


check_data = function(X, y = NULL) {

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

    if (nlevels(droplevels(y)) < 2) {
      stop("y must contain at least two classes.")
    }
  }
}