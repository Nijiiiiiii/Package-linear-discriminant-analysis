# Cette fonction permet de visualiser les résultats du modèle LDA sous forme de graphiques. 
# Elle prend en entrée le type de graphique souhaité, les données d'entrée X et éventuellement les étiquettes y pour la matrice de confusion.
# On peut visualiser la matrice de confusion, les probabilités prédites pour chaque classe ou la confiance des prédictions.
# on pourra ajouter d'autres types de graphiques à l'avenir.

plot = function(type, X, y = NULL) {

  # Vérification du type de graphique (trois graphiques pour l'instant)
  types <- c("confusion_matrix", "probability", "confidence")

  if (!type %in% types) {
    stop("Unknown plot type.")
  }

  # Calcul des prédictions et probabilités
  predictions <- self$predict(X)
  probabilities <- self$predict_proba(X)

  # Matrice de confusion
  if (type == "confusion_matrix") {

    if (is.null(y)) {
      stop("y is required for the confusion matrix.")
    }

    private$check_data(X, y)

    cm <- table(
      Actual = y,
      Predicted = predictions
    )

    cm_df <- as.data.frame(cm)

    return(
      ggplot2::ggplot(
        cm_df,
        ggplot2::aes(x = Predicted, y = Actual, fill = Freq)
      ) +
        ggplot2::geom_tile(color = "white") +
        ggplot2::geom_text(
          ggplot2::aes(label = Freq),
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

  # Heatmap des probabilités
  if (type == "probability") {

    prob_df <- as.data.frame(probabilities)

    prob_df$Observation <- seq_len(nrow(prob_df))

    prob_long <- tidyr::pivot_longer(
      prob_df,
      cols = -Observation,
      names_to = "Class",
      values_to = "Probability"
    )

    return(
      ggplot2::ggplot(
        prob_long,
        ggplot2::aes(
          x = Class,
          y = Observation,
          fill = Probability
        )
      ) +
        ggplot2::geom_tile(color = "white") +
        ggplot2::geom_text(
          ggplot2::aes(label = round(Probability, 3))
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

  # Confiance des prédictions
  if (type == "confidence") {

    confidence <- apply(probabilities, 1, max)

    confidence_df <- data.frame(
      Observation = seq_along(confidence),
      Predicted = predictions,
      Confidence = confidence
    )

    return(
      ggplot2::ggplot(
        confidence_df,
        ggplot2::aes(
          x = Observation,
          y = Confidence,
          fill = Predicted
        )
      ) +
        ggplot2::geom_col() +
        ggplot2::geom_text(
          ggplot2::aes(label = round(Confidence, 3)),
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
  }
}