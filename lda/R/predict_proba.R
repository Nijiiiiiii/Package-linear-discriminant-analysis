
# Méhode public dans la classe R6 "Linear Discriminant Analysis" pour prédire les probabilités d'appartenance aux classes d'un ensemble de nouvelles observations.
#
# Paramètre en entrée :
#   X : matrice ou data.frame (dim n x p)
#       Nouvelles observations à classifier.
#
# Objectif :
#   Calculer les probabilités d'appartenance de chaque observation
#   aux différentes classes apprises pendant fit().
#
# Vérifications :
#   - Le modèle doit avoir été entraîné avec fit().
#   - X doit être une matrice ou un data.frame.
#   - X ne doit pas contenir de NA.
#   - X doit posséder le même nombre de variables que les données
#     utilisées pendant fit().
#   - Les variables doivent être dans le même ordre.
#
# Calcule interne :
#   - Vérifier que le modèle est entraîné et que les données sont valides.
#   - Calculer les scores discriminants.
#   - Transformer les scores en probabilités.
#   - Retourner la matrice des probabilités.
#
# Retour :
#   Matrice de dimension n x K :
#   n = nombre d'observations
#   K = nombre de classes

predict_proba = function(X) {

  # Vérification des données d'entrée à l'aide de la méthode interne check_data()
  #--- A décommenter pour éviter la duplication de code
  #private$check_data(X)

      # Vérification du modèle entraîné (--methode à ajouter dans fit--)
      if (!is.matrix(private$coef) ||
          anyNA(private$coef) ||
          anyNA(private$intercept)) {
        stop("The model must be fitted before prediction.")
      }

# --------------------- A ssupprimer et remplacer par la methode check_data() pour éviter la duplication de code ---------------------
      # Vérification du type
      if (!is.matrix(X) && !is.data.frame(X)) {
        stop("X must be a matrix or a data.frame.")
      }

      # Vérification des NA
      if (anyNA(X)) {
        stop("X contains missing values.")
      }

      # Vérification des dimensions
      if (nrow(X) == 0 ||
          ncol(X) != ncol(private$coef)) {
        stop("X has an invalid number of observations or variables.")
      }

      # Vérification des types numériques
      if (!all(vapply(as.data.frame(X), is.numeric, logical(1)))) {
        stop("X must contain only numeric variables.")
      }
#---------------------- Fin de la partie à supprimer et remplacer par la methode check_data() pour éviter la duplication de code ---------------------

      # Vérification des noms et de l'ordre des variables
      if (!identical(colnames(X), private$variables)) {
        stop("X must contain the same variables in the same order.")
      }

      # Calcul des scores discriminants
      scores <- private$d(X)

      # Transformation Softmax
      probabilities <- matrix(
        NA_real_,
        nrow = ncol(scores),
        ncol = nrow(scores)
      )

      for (i in seq_len(ncol(scores))) {

        exp_scores <- exp(
          scores[, i] - max(scores[, i])
        )

        probabilities[i, ] <- exp_scores / sum(exp_scores)
      }

      # Noms des classes
      colnames(probabilities) <- private$class

      return(probabilities)
    }
    
    
# ---------------------------------------------- TEST ----------------------------------------------  
# Pour tester les deux methodes predict et predict_proba avec un jeu de données simulé et une classe LDA similaire avec seulement les éléments essentiels.




# lda_test <- R6::R6Class(
#   "LDA_Test",

#   # C'est juste une classe temporaire une classe temporaire de simulation

#  # Elle reprend uniquement :
#   #  - les attributs nécessaires à la prédiction ;
#  # - la fonction discriminante d() ;
# #  - nos deux méthodes predict_proba() et predict()

#   private = list(

#     # - Paramètres simulés de fit()

#     # 3 classes x 4 variables comme exemple
#     coef = matrix(
#       c(
#         2, 0, 0, 0,  # Setosa
#         0, 2, 0, 0,  # Versicolor
#         0, 0, 2, 0   # Virginica
#       ),
#       nrow = 3,
#       byrow = TRUE,
#       dimnames = list(
#         c("setosa", "versicolor", "virginica"),
#         c("Sepal.Length", "Sepal.Width",
#           "Petal.Length", "Petal.Width")
#       )
#     ),

#     # Intercepts simulés
#     intercept = c(0, 0, 0),

#     # Classes apprises par fit()
#     class = c("setosa", "versicolor", "virginica"),

#     # Variables utilisées pendant fit() (après selection de variable)
#     variables = c(
#       "Sepal.Length", "Sepal.Width",
#       "Petal.Length", "Petal.Width"
#     ),

#     #
#     # Fonction discriminante simulée
#     #

#     # Pour reproduire private$d défini dans le fit() de Niji.
#     d = function(X) {

#       nintercept <- matrix(
#         private$intercept,
#         ncol = nrow(X),
#         nrow = length(private$intercept)
#       )

#       return(
#         nintercept + private$coef %*% t(as.matrix(X))
#       )
#     }
#   ),

#   public = list(

#     #
#     # Méthode predict_proba()
#     #

#     predict_proba = function(X) {

#       # Vérification du modèle entraîné (--methode à ajouter dans fit--)
#       if (!is.matrix(private$coef) ||
#           anyNA(private$coef) ||
#           anyNA(private$intercept)) {
#         stop("The model must be fitted before prediction.")
#       }

#       # Vérification du type
#       if (!is.matrix(X) && !is.data.frame(X)) {
#         stop("X must be a matrix or a data.frame.")
#       }

#       # Vérification des NA
#       if (anyNA(X)) {
#         stop("X contains missing values.")
#       }

#       # Vérification des dimensions
#       if (nrow(X) == 0 ||
#           ncol(X) != ncol(private$coef)) {
#         stop("X has an invalid number of observations or variables.")
#       }

#       # Vérification des types numériques
#       if (!all(vapply(as.data.frame(X), is.numeric, logical(1)))) {
#         stop("X must contain only numeric variables.")
#       }

#       # Vérification des noms et de l'ordre des variables
#       if (!identical(colnames(X), private$variables)) {
#         stop("X must contain the same variables in the same order.")
#       }

#       # Calcul des scores discriminants
#       scores <- private$d(X)

#       # Transformation Softmax
#       probabilities <- matrix(
#         NA_real_,
#         nrow = ncol(scores),
#         ncol = nrow(scores)
#       )

#       for (i in seq_len(ncol(scores))) {

#         exp_scores <- exp(
#           scores[, i] - max(scores[, i])
#         )

#         probabilities[i, ] <- exp_scores / sum(exp_scores)
#       }

#       # Noms des classes
#       colnames(probabilities) <- private$class

#       return(probabilities)
#     },

#     # ------------------------------------
#     # Méthode predict()
#     #

#     predict = function(X) {

#       # Récupération des probabilités
#       probabilities <- self$predict_proba(X)

#       # Classe ayant la probabilité maximale
#       predicted_index <- max.col(probabilities)

#       predicted_class <- private$class[predicted_index]

#       return(
#         factor(
#           predicted_class,
#           levels = private$class
#         )
#       )
#     }
#   )
# )

# #------------------- Test deux methodes predit et predict_proba ---------------
# # nouvelles observations à classifier (valeurs sont  artificielles)

# X_test <- data.frame(
#   Sepal.Length = c(5, 0, 0),
#   Sepal.Width  = c(0, 5, 0),
#   Petal.Length = c(0, 0, 5),
#   Petal.Width  = c(0, 0, 0)
# )

# X_test

# # Créons notre objet :
# model_test <- lda_test$new()


# # testons les probabilités
# probabilities <- model_test$predict_proba(X_test)

# probabilities

# # prediction

# predictions <- model_test$predict(X_test)

# predictions

# # Chaque observation doit avoir une somme de probabilités égale à 1
# rowSums(probabilities)

# # Vérifier les dimensions : 3 observations x 3 classes
# dim(probabilities)

# # Vérifier les classes prédites
# predictions

# # Vérifier que les probabilités sont comprises entre 0 et 1
# all(probabilities >= 0 & probabilities <= 1)

# # Vérifier que chaque classe prédite correspond
# # à la probabilité maximale de sa ligne
# all(
#   as.character(predictions) ==
#     colnames(probabilities)[max.col(probabilities)]
# )

