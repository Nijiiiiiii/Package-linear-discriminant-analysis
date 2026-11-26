#' Linear Discriminant Analysis
#'
#' R6 class taht implement the Linear Discriminant Analysis (LDA) method
#'
#' @examples
#' mod <- lda$new()
#' mod$fit(iris[, 1:4], iris$Species)
#' mod$predict(iris[, 1:4])
#'
#' @importFrom R6 R6Class
#' @export
#'

lda <- R6::R6Class("Linear Discriminant Analysis",
                    private = list(
                      #attribut
                      coef = NA, #Matrice des coefficients
                      intercept = NA, #Intercept
                      covariance = NA, #Matrice de covariance
                      inv_covariance = NA, #Inverse de la matrice de covariance
                      select_variable = NA, #Paramètre lié à la sélection de variable [NULL, "forward", "backward","stepwise"]
                      qualitative = NA, #Paramètre lié à l'encodage des variables qualitative ["OHE","DISCRIM"]
                      #méthode interne
                      d = NA,
                      encoding = function(){},
                      variable_selection = function(){},
                      prob = NA,
                    ),

                    public = list(
                      #method
                      fit = function(X,y){}, #Entrainement du modèle
                      predict = function(X){},#Prédiction du modèle
                      predict_proba = function(X){}, #Prédiction de la proba d'appartenir aux classes
                      score = function(X,y,metric="accuracy"){},


                      print = function(){}, #Présentation de l'objet succinte
                      summary = function(){}, #Présentation détaillé de l'objet


                      #initialize
                        #Constructeur de la classe
                      initialize = function(variable_selection = NA, qualitative_variables = "OHE"){}
                    ),
                   #Getter
                   active = list(
                     coef = function() {
                       return(private$coef)
                     },
                     intercept = function() {
                       return(private$intercept)
                     },
                     covariance = function() {
                       return(private$covariance)
                     },
                     inv_covariance = function() {
                       return(private$inv_covariance)
                     },
                     parameters = function() {
                       return(list(selection_variable = private$select_variable, encoding = private$qualitative))
                     }

                   )


)
