# Méthode public dans la classe R6 "Linear Discriminant Analysis" pour prédire les classes d'un ensemble de nouvelles observations.
#
# Paramètre en entrée :
#   X : matrice ou data.frame (dim n x p)
#       Nouvelles observations à classifier.
#
# Objectif :
#   Attribuer une classe à chaque observation.
#
# Vérifications :
#   - Le modèle doit avoir été entraîné.
#   - Les vérifications de X sont déléguées à predict_proba().
#
# Calcule interne :
#   - Appel de predict_proba(X).
#   - Recherche de la probabilité maximale pour chaque observation.
#   - Récupération de la classe correspondante.
#
# Retour :
#   Un facteur contenant les classes prédites.



predict = function(X) {



  # Récupération des probabilités calculées par predict_proba().
      probabilities <- self$predict_proba(X)

    # Recherche de l'indice de la probabilité maximale
    # et pour chaque observation.
      predicted_index <- max.col(probabilities)
      
    # Récupération des noms des classes.
    # Ils proviennent des lignes de coef calculées dans fit().
      predicted_class <- private$class[predicted_index]
    
    # Conversion en facteur pour conserver les modalités
    # et leur ordre définis pendant l'entraînement.
      return(
        factor(
          predicted_class,
          levels = private$class
        )
      )
    }
    
    
#---------------------------------------------------------------------------
    
# tester les deux methodes predict et predict_proba avec un jeu de données simulé et une classe LDA similaire avec seulement les éléme