# Application Shiny pour le package LDA (analyse discriminante linéaire)


# L'application ne calcule pas la LDA elle-même : elle appelle la classe R6 "LDA".
# Tout ce qui dépend de la classe est dans la partie "Lien avec le package".
# Si la classe change (noms, arguments), il suffit de modifier cette partie.

library(shiny)
if (!exists("LDA")) library(lda)   # changer le nom si le package est renommé


# ---- Lien avec le package -------------------------

# créer un modèle (arguments de initialize dans le diagramme de la classe)
make_model <- function(selection, encoding, alpha) {
  LDA$new(variable_selection = if (selection == "none") NA else selection,
          encoding = encoding,
          alpha = alpha)
}

# entraîner le modèle
model_fit <- function(model, X, y) {
  model$fit(X, y)
  invisible(model)
}

# classe prédite + probabilité dans un seul dataframe.
# Le diagramme indique que predict_proba renvoie une matrice  K x n
# (classes en lignes) : on la retourne  si besoin pour avoir une  ligne
# par individu.
model_predict <- function(model, newX, classes) {
  pred <- model$predict(newX)
  P <- as.matrix(model$predict_proba(newX))
  n <- nrow(newX)
  if (nrow(P) != n && ncol(P) == n) P <- t(P)
  if (is.null(colnames(P))) {
    colnames(P) <- if (ncol(P) == length(classes)) classes else
      paste0("classe", seq_len(ncol(P)))
  }
  colnames(P) <- paste0("proba_", colnames(P))
  data.frame(prediction = pred, P, check.names = FALSE, row.names = NULL)
}

# graphiques : type = par exemple "confusion_matrix" ou "confidence"
model_plot <- function(model, type, X, y) {
  p <- model$plot(type, X, y)
  print(p)
}

# texte de print() : la méthode peut ne pas être fini dans la classe
model_text <- function(fun) {
  out <- tryCatch(utils::capture.output(invisible(fun())),
                  error = function(e) paste("Indisponible :", conditionMessage(e)))
  if (length(out) == 0 || all(!nzchar(out))) {
    "Rien à afficher pour l'instant (cette méthode n'est pas terminée dans la classe)."
  } else {
    out
  }
}

# On lance summary() une seule fois. Dans la classe, elle affiche un texte avec
# cat() ET renvoie (de façon invisible) une liste : selection_method, alpha,
# variables_used, variables_removed, priors, means, functions, covariance.
# On garde les deux : le texte, et la liste pour afficher de beaux tableaux.
model_summary <- function(model) {
  res <- NULL
  out <- tryCatch(utils::capture.output(res <- model$summary()),
                  error = function(e) paste("Indisponible :", conditionMessage(e)))
  if (length(out) == 0 || all(!nzchar(out))) {
    out <- "Rien à afficher pour l'instant (cette méthode n'est pas terminée dans la classe)."
  }
  list(text = out, value = if (is.list(res)) res else NULL)
}


# ---- Fonctions utiles -------------------------

# lire un fichier texte (avec le séparateur choisi) ou un fichier Excel
read_data <- function(path, name, sep) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Le package 'readxl' est nécessaire pour lire les fichiers Excel.")
    }
    as.data.frame(readxl::read_excel(path))
  } else {
    utils::read.delim(path, sep = sep, stringsAsFactors = FALSE,
                      check.names = FALSE)
  }
}

# une ligne par variable : type, valeurs manquantes, nombre de valeurs différentes
column_summary <- function(d) {
  data.frame(
    Variable = names(d),
    Type = ifelse(vapply(d, is.numeric, logical(1)), "numérique", "catégorielle"),
    Manquantes = vapply(d, function(x) sum(is.na(x)), numeric(1)),
    Valeurs_différentes = vapply(d, function(x) length(unique(x)), numeric(1)),
    check.names = FALSE, row.names = NULL
  )
}

step_box <- function(title, ..., hint = NULL) {
  div(class = "step-box",
      div(class = "step-title", title),
      if (!is.null(hint)) div(class = "hint", hint),
      ...)
}


# ---- Métriques et interprétation (AJOUT) -------------------------

# Ce bloc a été ajouté : rien de ce qui précède n'est modifié.
# Il appelle les méthodes score() et interpret() de la classe, calcule le
# détail PAR CLASSE à partir de la matrice de confusion (score() ne renvoie que
# la moyenne des classes) et fabrique les phrases d'explication.

# nombres à la française (virgule décimale)
fr_num <- function(x, digits = 2) {
  format(round(x, digits), nsmall = digits, decimal.mark = ",", trim = TRUE)
}
fr_pct <- function(x, digits = 1) paste0(fr_num(100 * x, digits), " %")
fr_signed <- function(x, digits = 2) {
  sub(".", ",", sprintf(paste0("%+.", digits, "f"), x), fixed = TRUE)
}
fr_ind <- function(n) paste(n, if (n > 1) "individus" else "individu")

# un tableau par classe : effectif, nombre de prédits, bien classés,
# précision, rappel, F1 (mêmes règles que score() dans la classe :
# une valeur impossible à calculer (division par 0) vaut 0)
metric_class_table <- function(y, pred, classes) {
  y    <- factor(as.character(y), levels = classes)
  pred <- factor(as.character(pred), levels = classes)
  cm   <- table(y, pred)
  good      <- diag(cm)          # bien classés
  support   <- rowSums(cm)       # individus réellement dans la classe
  predicted <- colSums(cm)       # individus prédits dans la classe
  precision <- ifelse(predicted > 0, good / predicted, 0)
  recall    <- ifelse(support > 0, good / support, 0)
  f1        <- ifelse(precision + recall > 0,
                      2 * precision * recall / (precision + recall), 0)
  data.frame(Classe = classes, Effectif = as.integer(support),
             Predits = as.integer(predicted), Bien_classes = as.integer(good),
             Precision = as.numeric(precision), Rappel = as.numeric(recall),
             F1 = as.numeric(f1), stringsAsFactors = FALSE, row.names = NULL)
}

# phrases d'explication pour une classe (une ligne de metric_class_table)
class_metric_comments <- function(row) {
  cl <- row$Classe
  precision <- if (row$Predits == 0) {
    paste0("Aucun individu n'a été prédit « ", cl, " » : la précision est fixée à 0.")
  } else {
    paste0("Parmi les ", fr_ind(row$Predits), " prédits « ", cl, " », ",
           row$Bien_classes, if (row$Bien_classes > 1) " le sont" else " l'est",
           " vraiment.")
  }
  recall <- if (row$Effectif == 0) {
    paste0("Aucun individu « ", cl, " » dans les données évaluées : le rappel est fixé à 0 ",
           "et cette classe est ignorée dans les moyennes.")
  } else {
    paste0("Parmi les ", fr_ind(row$Effectif), " qui sont réellement « ", cl, " », ",
           row$Bien_classes, if (row$Bien_classes > 1) " ont été retrouvés" else " a été retrouvé",
           " par le modèle.")
  }
  f1 <- "Résume la précision et le rappel de cette classe en un seul nombre (1 = parfait, 0 = très mauvais)."
  c(Precision = precision, Rappel = recall, F1 = f1)
}

# toutes les métriques d'un modèle sur (X, y) :
#  - globales et moyennes sur les classes : méthode score() de la classe
#  - détail par classe : calculé ici à partir de la matrice de confusion
model_metrics <- function(model, X, y, classes) {
  y    <- factor(as.character(y), levels = classes)
  pred <- model$predict(X)
  per_class <- metric_class_table(y, pred, classes)

  metric_names <- c("accuracy", "error_rate", "precision", "recall", "f1")
  global <- vapply(metric_names, function(m) model$score(X, y, metric = m),
                   numeric(1))

  n    <- sum(per_class$Effectif)
  good <- sum(per_class$Bien_classes)
  bad  <- n - good

  comments <- c(
    accuracy = paste0("Parmi les ", fr_ind(n), " évalués, ", good,
                      if (good > 1) " sont correctement classés." else " est correctement classé."),
    error_rate = paste0("Parmi les ", fr_ind(n), " évalués, ", bad,
                        if (bad > 1) " sont mal classés." else " est mal classé."),
    precision = paste0("En moyenne sur les classes, quand le modèle annonce une classe, ",
                       "il a raison dans ", fr_pct(global[["precision"]], 0),
                       " des cas. Chaque classe compte autant, même si elle est rare."),
    recall = paste0("En moyenne sur les classes, le modèle retrouve ",
                    fr_pct(global[["recall"]], 0),
                    " des individus qui appartiennent réellement à la classe."),
    f1 = paste0("Résume la précision et le rappel en un seul nombre (1 = parfait, ",
                "0 = très mauvais) ; il est bas dès que l'un des deux est bas."))

  class_comments <- lapply(seq_len(nrow(per_class)),
                           function(i) class_metric_comments(per_class[i, ]))
  names(class_comments) <- per_class$Classe

  # tableau « long » pour le téléchargement (noms de colonnes sans accent)
  one <- function(level, cl, metric, value, comment) {
    data.frame(Niveau = level, Classe = cl, Metrique = metric,
               Valeur = round(value, 4), Commentaire = comment,
               stringsAsFactors = FALSE)
  }
  long <- rbind(
    one("Global", "", "accuracy", global[["accuracy"]], comments[["accuracy"]]),
    one("Global", "", "error_rate", global[["error_rate"]], comments[["error_rate"]]),
    one("Moyenne des classes", "", "precision", global[["precision"]], comments[["precision"]]),
    one("Moyenne des classes", "", "recall", global[["recall"]], comments[["recall"]]),
    one("Moyenne des classes", "", "f1", global[["f1"]], comments[["f1"]]),
    do.call(rbind, lapply(seq_len(nrow(per_class)), function(i) {
      cl <- per_class$Classe[i]
      rbind(
        one("Classe", cl, "precision", per_class$Precision[i], class_comments[[cl]][["Precision"]]),
        one("Classe", cl, "recall", per_class$Rappel[i], class_comments[[cl]][["Rappel"]]),
        one("Classe", cl, "f1", per_class$F1[i], class_comments[[cl]][["F1"]]))
    })))
  rownames(long) <- NULL

  confusion <- as.data.frame.matrix(table(Observé = y, Prédit = pred))

  list(global = global, comments = comments, per_class = per_class,
       class_comments = class_comments, long = long, confusion = confusion, n = n)
}

# une « carte » : titre + valeur + phrase d'explication
metric_card <- function(label, value_text, comment) {
  div(class = "metric-card",
      div(class = "metric-head",
          span(class = "metric-label", label),
          span(class = "metric-value", value_text)),
      div(class = "metric-comment", comment))
}

# interpret() de la classe + coefficients standardisés CENTRÉS.
# Le coefficient d'une classe seul ne dit rien (sur iris, Sepal.Length est
# positif pour les 3 classes) : ce qui discrimine, c'est l'écart entre les
# classes. On retire donc, pour chaque variable, la moyenne des classes.
model_interpretation <- function(model) {
  it <- model$interpret()
  it$Centered <- it$Standardized_Coefficient -
    stats::ave(it$Standardized_Coefficient, it$Variable)
  it
}

# importance globale d'une variable = écart entre la classe où son coefficient
# standardisé est le plus grand et celle où il est le plus petit
variable_importance <- function(it) {
  spread <- tapply(it$Standardized_Coefficient, it$Variable,
                   function(x) max(x) - min(x))
  out <- data.frame(Variable = names(spread), Amplitude = as.numeric(spread),
                    stringsAsFactors = FALSE, row.names = NULL)
  out <- out[order(-out$Amplitude), , drop = FALSE]
  top <- max(out$Amplitude)
  out$Importance_relative <- if (top > 0) out$Amplitude / top else 0
  rownames(out) <- NULL
  out
}

# phrases pour une classe : variables qui poussent vers elle / contre elle
class_interpretation <- function(it, class_name, top = 3) {
  d <- it[it$Class == class_name, , drop = FALSE]
  threshold <- 0.05 * max(abs(it$Centered))   # ignorer les effets négligeables
  up <- d[d$Centered > threshold, , drop = FALSE]
  up <- utils::head(up[order(-up$Centered), , drop = FALSE], top)
  down <- d[d$Centered < -threshold, , drop = FALSE]
  down <- utils::head(down[order(down$Centered), , drop = FALSE], top)
  fmt <- function(x) paste0(x$Variable, " (", fr_signed(x$Centered), ")", collapse = ", ")
  list(
    up = if (nrow(up) > 0) paste0(
      "Variables qui poussent vers cette classe (plus elles sont élevées, plus l'individu ",
      "ressemble à cette classe) : ", fmt(up), "."),
    down = if (nrow(down) > 0) paste0(
      "Variables qui éloignent de cette classe (plus elles sont élevées, plus l'individu ",
      "ressemble aux autres classes) : ", fmt(down), "."),
    none = if (nrow(up) == 0 && nrow(down) == 0)
      "Aucune variable ne distingue nettement cette classe des autres.")
}

# variable illustrative : moyenne par classe prédite (numérique) ou tableau
# croisé avec la classe prédite (catégorielle)
illustrative_table <- function(col, pred) {
  if (is.numeric(col)) {
    data.frame(`Classe prédite` = c(levels(pred), "Ensemble"),
               Effectif = c(as.integer(table(pred)), length(col)),
               `Moyenne` = c(as.numeric(tapply(col, pred, mean)), mean(col)),
               check.names = FALSE, row.names = NULL)
  } else {
    m <- as.data.frame.matrix(table(pred, as.character(col)))
    data.frame(`Classe prédite` = rownames(m), m, check.names = FALSE, row.names = NULL)
  }
}


# ---- Interface utilisateur --------------------

ui <- fluidPage(
  tags$head(tags$style(HTML("
    .step-box { background:#f7f9fc; border:1px solid #d9e2ef;
                border-radius:8px; padding:14px 18px; margin-bottom:14px; }
    .step-title { font-weight:600; font-size:18px; margin-bottom:4px; }
    .hint { color:#5b6b7f; font-size:13px; margin-bottom:10px; }
  "))),
  
  titlePanel("Analyse discriminante linéaire"),
  div(class = "hint",
      "Suivez les onglets de gauche à droite : 1. Données, 2. Paramètres,",
      "3. Résultats, 4. Prédiction."),
  
  tabsetPanel(
    id = "tabs",
    
    # --------- 1. données
    tabPanel("1. Données", value = "data", br(),
             step_box("Déposez vos données ici",
                      hint = paste("Une ligne par individu, une colonne par variable.",
                                   "Une colonne doit contenir la catégorie à prédire."),
                      fileInput("file", "Choisir un fichier (.txt, .csv, .tsv, .xlsx)",
                                accept = c(".txt", ".csv", ".tsv", ".xlsx", ".xls"),
                                buttonLabel = "Parcourir...",
                                placeholder = "Aucun fichier choisi"),
                      radioButtons("sep", "Séparateur du fichier texte",
                                   choices = c("Tabulation" = "\t", "Point-virgule" = ";",
                                               "Virgule" = ","),
                                   inline = TRUE),
                      actionButton("example", "Ou essayer avec les données d'exemple (iris)")
             ),
             conditionalPanel("output.data_loaded",
                              step_box("Vos données",
                                       textOutput("data_info"),
                                       h5("Variables"),
                                       tableOutput("data_types"),
                                       h5("Premières lignes"),
                                       tableOutput("data_preview")
                              )
             )
    ),
    
    # ---------------------- 2. paramètres
    tabPanel("2. Paramètres", value = "settings", br(),
             conditionalPanel("!output.data_loaded",
                              div(class = "hint", "Chargez d'abord vos données (onglet 1).")),
             conditionalPanel("output.data_loaded",
                              step_box("Que voulez-vous prédire ?",
                                       hint = "La cible : une variable catégorielle avec 2 classes ou plus.",
                                       selectInput("target", "Variable cible (y)", choices = NULL)
                              ),
                              step_box("Quelles variables utiliser ?",
                                       hint = paste("Les variables explicatives (X) sont utilisées par le",
                                                    "modèle. Les variables illustratives servent seulement",
                                                    "à reconnaître les lignes (identifiant, nom...).",
                                                    "Une variable cochée comme illustrative est retirée de X."),
                                       checkboxGroupInput("features", "Variables explicatives (X)",
                                                          choices = NULL),
                                       checkboxGroupInput("illus", "Variables illustratives", choices = NULL)
                              ),
                              step_box("Options",
                                       radioButtons("selection", "Sélection de variables",
                                                    choices = c("Aucune" = "none", "Forward (ascendante)" = "forward",
                                                                "Backward (descendante)" = "backward")),
                                       conditionalPanel("input.selection != 'none'",
                                                        numericInput("alpha", "Seuil alpha de la sélection",
                                                                     value = 0.05, min = 0.001, max = 0.5, step = 0.01)),
                                       selectInput("encoding", "Encodage des variables catégorielles",
                                                   choices = c("One-hot encoding (OHE)" = "OHE")),
                                       checkboxInput("drop_na", "Supprimer les lignes avec valeurs manquantes",
                                                     TRUE)
                              ),
                              actionButton("fit", "Entraîner le modèle", class = "btn-primary btn-lg")
             )
    ),
    
    # ------------------------- 3. résultats
    tabPanel("3. Résultats", value = "results", br(),
             conditionalPanel("!output.model_ready",
                              div(class = "hint", "Entraînez d'abord un modèle (onglet 2).")),
             conditionalPanel("output.model_ready",
                              step_box("Le modèle est-il bon ?",
                                       hint = "Calculé sur les données d'apprentissage.",
                                       textOutput("accuracy"),
                                       tableOutput("confusion")
                              ),
                              step_box("Modèle",
                                       verbatimTextOutput("model_print"),
                                       uiOutput("selected_vars")
                              ),
                              step_box("Probabilités a priori", tableOutput("priors_table")),
                              step_box("Moyennes par classe", tableOutput("means_table")),
                              step_box("Fonctions de classement",
                                       hint = paste("Un nouvel individu est affecté à la classe qui a le",
                                                    "score le plus élevé : score = constante + somme",
                                                    "(coefficient x variable)."),
                                       tableOutput("functions_table")
                              ),
                              step_box("Texte complet de summary()", verbatimTextOutput("model_summary")),
                              step_box("Graphiques",
                                       selectInput("plot_type", "Graphique",
                                                   choices = c("Matrice de confusion" = "confusion_matrix",
                                                               "Confiance des prédictions" = "confidence")),
                                       plotOutput("model_plot")
                              )
             )
    ),
    
    # ------------------------- Métriques (AJOUT)
    tabPanel("Métriques", value = "metrics", br(),
             tags$style(HTML("
               .metric-card { background:#fff; border:1px solid #d9e2ef; border-radius:6px;
                              padding:8px 12px; margin-bottom:8px; }
               .metric-head { display:flex; justify-content:space-between; align-items:baseline; }
               .metric-label { font-weight:600; }
               .metric-value { font-size:20px; font-weight:600; color:#2a5d9f; }
               .metric-comment { color:#5b6b7f; font-size:13px; margin-top:2px; }
               .class-title { font-weight:600; margin:10px 0 6px 0; }
             ")),
             conditionalPanel("!output.model_ready",
                              div(class = "hint", "Entraînez d'abord un modèle (onglet 2).")),
             conditionalPanel("output.model_ready",
                              step_box("Sur quelles données évaluer le modèle ?",
                                       hint = paste("Sur les données d'apprentissage, le résultat est optimiste",
                                                    "(le modèle est évalué sur les individus qui ont servi à le",
                                                    "construire). Un fichier de test donne une évaluation plus honnête."),
                                       radioButtons("met_source", NULL,
                                                    choices = c("Données d'apprentissage" = "train",
                                                                "Fichier de test (avec la variable cible)" = "test"),
                                                    inline = TRUE),
                                       conditionalPanel("input.met_source == 'test'",
                                                        radioButtons("met_sep", "Séparateur du fichier texte",
                                                                     choices = c("Tabulation" = "\t", "Point-virgule" = ";",
                                                                                 "Virgule" = ","), inline = TRUE),
                                                        fileInput("met_file", "Choisir le fichier de test",
                                                                  accept = c(".txt", ".csv", ".tsv", ".xlsx", ".xls"),
                                                                  buttonLabel = "Parcourir...",
                                                                  placeholder = "Aucun fichier choisi")),
                                       uiOutput("met_context")
                              ),
                              step_box("Vue d'ensemble", uiOutput("met_global")),
                              step_box("Moyenne sur les classes",
                                       hint = "Chaque classe compte autant dans la moyenne, quel que soit son effectif.",
                                       uiOutput("met_macro")),
                              step_box("Détail par classe", uiOutput("met_by_class"),
                                       tableOutput("met_class_table")),
                              step_box("Matrice de confusion",
                                       hint = "Lignes : classe réelle. Colonnes : classe prédite par le modèle.",
                                       tableOutput("met_confusion")),
                              downloadButton("met_download", "Télécharger les métriques (CSV)")
             )
    ),

    # ------------------------- Interprétation (AJOUT)
    tabPanel("Interprétation", value = "interpretation", br(),
             conditionalPanel("!output.model_ready",
                              div(class = "hint", "Entraînez d'abord un modèle (onglet 2).")),
             conditionalPanel("output.model_ready",
                              step_box("Comment lire cet onglet ?",
                                       hint = paste("Les coefficients sont standardisés (multipliés par l'écart-type",
                                                    "intra-classe de la variable) : ils sont donc comparables d'une variable",
                                                    "à l'autre. Le coefficient « centré » compare chaque classe à la moyenne",
                                                    "des classes : positif, la variable pousse vers cette classe ; négatif,",
                                                    "elle pousse vers les autres. Ces lectures sont indicatives : deux",
                                                    "variables très corrélées se partagent leur effet. Une variable",
                                                    "qualitative encodée apparaît sous la forme d'une colonne par modalité",
                                                    "(variable_modalité).")),
                              step_box("Vue globale : quelles variables comptent ?",
                                       uiOutput("int_global_text"),
                                       plotOutput("int_importance_plot", height = "300px"),
                                       tableOutput("int_importance_table")),
                              step_box("Par classe : qu'est-ce qui caractérise chaque classe ?",
                                       uiOutput("int_by_class"),
                                       plotOutput("int_class_plot", height = "400px")),
                              step_box("Tableau complet des coefficients", tableOutput("int_table")),
                              uiOutput("int_illus_box")
             )
    ),

    # ----------------- 4. prédiction
    tabPanel("4. Prédiction", value = "predict", br(),
             conditionalPanel("!output.model_ready",
                              div(class = "hint", "Entraînez d'abord un modèle (onglet 2).")),
             conditionalPanel("output.model_ready",
                              step_box("Un seul individu",
                                       hint = "Remplissez le formulaire, puis cliquez sur Prédire.",
                                       uiOutput("indiv_form"),
                                       actionButton("predict_one", "Prédire", class = "btn-primary"),
                                       tableOutput("indiv_result")
                              ),
                              step_box("Plusieurs individus (un fichier)",
                                       hint = paste("Le fichier doit avoir les mêmes colonnes que les données",
                                                    "d'apprentissage (sans la cible). Téléchargez le modèle",
                                                    "de fichier pour voir le format."),
                                       downloadButton("template", "Télécharger un modèle de fichier"),
                                       br(), br(),
                                       radioButtons("sep_new", "Séparateur du fichier texte",
                                                    choices = c("Tabulation" = "\t", "Point-virgule" = ";",
                                                                "Virgule" = ","), inline = TRUE),
                                       fileInput("newfile", "Choisir votre fichier",
                                                 accept = c(".txt", ".csv", ".tsv", ".xlsx", ".xls"),
                                                 buttonLabel = "Parcourir...",
                                                 placeholder = "Aucun fichier choisi"),
                                       tableOutput("file_result"),
                                       downloadButton("download", "Télécharger les prédictions")
                              )
             )
    )
  )
)


# ---- Serveur -----------------------------

server <- function(input, output, session) {
  
  rv <- reactiveValues(data = NULL, name = NULL)
  fit_result <- reactiveVal(NULL)
  indiv_res <- reactiveVal(NULL)
  file_res <- reactiveVal(NULL)
  
  # indicateurs utilisés par les panneaux
  output$data_loaded <- reactive(!is.null(rv$data))
  output$model_ready <- reactive(!is.null(fit_result()))
  outputOptions(output, "data_loaded", suspendWhenHidden = FALSE)
  outputOptions(output, "model_ready", suspendWhenHidden = FALSE)
  
  # --- 1. données ---
  observeEvent(list(input$file, input$sep), {
    req(input$file)
    d <- tryCatch(
      read_data(input$file$datapath, input$file$name, input$sep),
      error = function(e) {
        showNotification(paste("Impossible de lire le fichier :",
                               conditionMessage(e)), type = "error")
        NULL
      })
    if (is.null(d)) return()
    if (ncol(d) < 2) {
      showNotification("Une seule colonne trouvée. Vérifiez le séparateur.",
                       type = "warning")
    }
    rv$data <- d
    rv$name <- input$file$name
    fit_result(NULL)
  })
  
  observeEvent(input$example, {
    rv$data <- iris
    rv$name <- "iris (exemple)"
    fit_result(NULL)
  })
  
  output$data_info <- renderText({
    req(rv$data)
    paste0(rv$name, " : ", nrow(rv$data), " lignes, ", ncol(rv$data), " colonnes")
  })
  output$data_types <- renderTable(column_summary(req(rv$data)))
  output$data_preview <- renderTable(head(req(rv$data), 8))
  
  # remplir les menus des paramètres
  observeEvent(rv$data, {
    d <- rv$data
    updateSelectInput(session, "target", choices = names(d),
                      selected = names(d)[ncol(d)])
  })
  observeEvent(list(rv$data, input$target), {
    req(rv$data, input$target)
    cols <- setdiff(names(rv$data), input$target)
    updateCheckboxGroupInput(session, "features", choices = cols, selected = cols)
    updateCheckboxGroupInput(session, "illus", choices = cols,
                             selected = character(0))
  })
  
  # --- 2. entraînement ---
  observeEvent(input$fit, {
    err <- function(msg) showNotification(msg, type = "error", duration = 8)
    
    d <- rv$data
    if (is.null(d)) return(err("Chargez d'abord un fichier de données (onglet 1)."))
    
    feats <- setdiff(input$features, input$illus)
    if (length(feats) < 1) return(err("Choisissez au moins une variable explicative."))
    
    y <- d[[input$target]]
    if (is.numeric(y) && length(unique(y)) > 10) {
      return(err("La cible doit être catégorielle (celle-ci semble continue)."))
    }
    y <- factor(y)
    X <- d[, feats, drop = FALSE]
    
    if (input$drop_na) {
      keep <- stats::complete.cases(X) & !is.na(y)
      if (any(!keep)) {
        showNotification(paste(sum(!keep), "ligne(s) avec valeurs manquantes supprimée(s)."),
                         type = "warning")
      }
      X <- X[keep, , drop = FALSE]
      y <- droplevels(y[keep])
    }
    
    if (nlevels(y) < 2) return(err("La cible doit avoir au moins 2 classes."))
    if (any(table(y) < 2)) return(err("Chaque classe doit avoir au moins 2 individus."))
    
    alpha <- if (is.null(input$alpha) || is.na(input$alpha)) 0.05 else input$alpha
    
    res <- tryCatch(
      withProgress(message = "Entraînement du modèle...", value = 0.5, {
        mod <- make_model(input$selection, input$encoding, alpha)
        model_fit(mod, X, y)
        pred <- tryCatch(mod$predict(X), error = function(e) NULL)
        list(model = mod, X = X, y = y, feats = feats, illus = input$illus,
             classes = levels(y), pred = pred, alpha = alpha,
             selection = input$selection, summ = model_summary(mod))
      }),
      error = function(e) {
        showNotification(paste("Le modèle n'a pas pu être entraîné :",
                               conditionMessage(e)),
                         type = "error", duration = NULL)
        NULL
      })
    if (is.null(res)) return()
    
    fit_result(res)
    indiv_res(NULL)
    file_res(NULL)
    updateTabsetPanel(session, "tabs", selected = "results")
  })
  
  # --- 3. résultats ---
  output$accuracy <- renderText({
    f <- req(fit_result())
    if (is.null(f$pred)) return("Taux de bonne classification indisponible.")
    paste0("Taux de bonne classification : ", round(100 * mean(f$pred == f$y), 1),
           " %  (", sum(f$pred != f$y), " erreurs sur ", length(f$y), ")")
  })
  
  output$confusion <- renderTable({
    f <- req(fit_result())
    req(f$pred)
    as.data.frame.matrix(table(Observé = f$y, Prédit = f$pred))
  }, rownames = TRUE)
  
  output$model_print <- renderText(
    paste(model_text(function() req(fit_result())$model$print()), collapse = "\n"))
  
  output$model_summary <- renderText(
    paste(req(fit_result())$summ$text, collapse = "\n"))
  
  # variables utilisées / retirées, d'après la liste renvoyée par summary()
  output$selected_vars <- renderUI({
    s <- req(fit_result())$summ$value
    if (is.null(s)) return(NULL)
    m <- s$selection_method
    sel <- if (is.null(m) || isTRUE(is.na(m))) "aucune" else
      paste0(m, " (alpha = ", s$alpha, ")")
    tagList(
      p(strong("Sélection de variables : "), sel),
      p(strong("Variables utilisées : "), paste(s$variables_used, collapse = ", ")),
      if (length(s$variables_removed) > 0) {
        p(strong("Variables retirées : "), paste(s$variables_removed, collapse = ", "))
      }
    )
  })
  
  # tableaux construits à partir de la liste renvoyé par summary()
  summary_value <- function() {
    s <- req(fit_result())$summ$value
    validate(need(!is.null(s), "Pas encore disponible."))
    s
  }
  
  output$priors_table <- renderTable({
    s <- summary_value()
    data.frame(Classe = names(s$priors), Probabilité = as.numeric(s$priors))
  }, digits = 4)
  
  output$means_table <- renderTable(as.data.frame(summary_value()$means),
                                    rownames = TRUE, digits = 4)
  
  output$functions_table <- renderTable(as.data.frame(summary_value()$functions),
                                        rownames = TRUE, digits = 4)
  
  output$model_plot <- renderPlot({
    f <- req(fit_result())
    model_plot(f$model, input$plot_type, f$X, f$y)
  })
  
  # --- 4. prédiction ---
  output$indiv_form <- renderUI({
    f <- req(fit_result())
    lapply(seq_along(f$feats), function(i) {
      col <- f$feats[i]
      x <- f$X[[col]]
      if (is.numeric(x)) {
        numericInput(paste0("v_", i), col, value = round(stats::median(x), 3))
      } else {
        selectInput(paste0("v_", i), col, choices = sort(unique(as.character(x))))
      }
    })
  })
  
  observeEvent(input$predict_one, {
    f <- req(fit_result())
    vals <- lapply(seq_along(f$feats), function(i) {
      v <- input[[paste0("v_", i)]]
      if (is.numeric(f$X[[f$feats[i]]])) as.numeric(v) else as.character(v)
    })
    names(vals) <- f$feats
    newX <- as.data.frame(vals, stringsAsFactors = FALSE, check.names = FALSE)
    res <- tryCatch(model_predict(f$model, newX, f$classes),
                    error = function(e) {
                      showNotification(paste("La prédiction a échoué :",
                                             conditionMessage(e)), type = "error")
                      NULL
                    })
    indiv_res(res)
  })
  output$indiv_result <- renderTable(req(indiv_res()))
  
  output$template <- downloadHandler(
    filename = function() "modele_fichier.txt",
    content = function(file) {
      f <- req(fit_result())
      tpl <- f$X[seq_len(min(3, nrow(f$X))), , drop = FALSE]
      utils::write.table(tpl, file, sep = "\t", row.names = FALSE, quote = FALSE)
    }
  )
  
  observeEvent(list(input$newfile, input$sep_new), {
    req(input$newfile)
    f <- req(fit_result())
    nd <- tryCatch(
      read_data(input$newfile$datapath, input$newfile$name, input$sep_new),
      error = function(e) {
        showNotification(paste("Impossible de lire le fichier :",
                               conditionMessage(e)), type = "error")
        NULL
      })
    if (is.null(nd)) return()
    
    missing_cols <- setdiff(f$feats, names(nd))
    if (length(missing_cols) > 0) {
      showNotification(paste("Colonne(s) manquante(s) dans le fichier :",
                             paste(missing_cols, collapse = ", ")),
                       type = "error", duration = 8)
      file_res(NULL)
      return()
    }
    
    res <- tryCatch(model_predict(f$model, nd[, f$feats, drop = FALSE], f$classes),
                    error = function(e) {
                      showNotification(paste("La prédiction a échoué :",
                                             conditionMessage(e)), type = "error")
                      NULL
                    })
    if (is.null(res)) return()
    
    # garder les variables illustratives présentes dans le fichier,
    # pour reconnaître les lignes
    illus <- intersect(f$illus, names(nd))
    file_res(cbind(nd[, illus, drop = FALSE], res))
  })
  
  output$file_result <- renderTable(head(req(file_res()), 50))
  
  output$download <- downloadHandler(
    filename = function() "predictions.csv",
    content = function(file) utils::write.csv(req(file_res()), file, row.names = FALSE)
  )

  # ======================================================================
  # AJOUT : onglets "Métriques" et "Interprétation"
  # ======================================================================

  # nom de la cible au moment de l'entraînement (fit_result ne le garde pas)
  fit_target <- reactiveVal(NULL)
  observeEvent(fit_result(), fit_target(input$target))

  # --- Métriques : fichier de test éventuel ---
  met_test_raw <- reactiveVal(NULL)
  observeEvent(list(input$met_file, input$met_sep), {
    req(input$met_file)
    nd <- tryCatch(
      read_data(input$met_file$datapath, input$met_file$name, input$met_sep),
      error = function(e) {
        showNotification(paste("Impossible de lire le fichier :",
                               conditionMessage(e)), type = "error")
        NULL
      })
    met_test_raw(nd)
  })

  # données sur lesquelles on évalue : apprentissage ou fichier de test
  met_eval <- reactive({
    f <- req(fit_result())
    if (identical(input$met_source, "test")) {
      nd <- met_test_raw()
      validate(need(!is.null(nd), "Choisissez un fichier de test."))
      target <- fit_target()
      validate(need(!is.null(target), "Cible inconnue : réentraînez le modèle."))
      missing_cols <- setdiff(c(f$feats, target), names(nd))
      validate(need(length(missing_cols) == 0,
                    paste("Colonne(s) manquante(s) dans le fichier de test :",
                          paste(missing_cols, collapse = ", "))))
      X <- nd[, f$feats, drop = FALSE]
      y <- nd[[target]]
      keep <- stats::complete.cases(X) & !is.na(y)
      X <- X[keep, , drop = FALSE]
      y <- factor(as.character(y[keep]))
      validate(need(nrow(X) > 0, "Aucune ligne complète dans le fichier de test."))
      unknown <- setdiff(levels(y), f$classes)
      validate(need(length(unknown) == 0,
                    paste("Le fichier de test contient des classes inconnues du modèle :",
                          paste(unknown, collapse = ", "))))
      list(X = X, y = y, source = "test", dropped = sum(!keep),
           label = paste0("fichier de test « ", input$met_file$name, " » (",
                          nrow(X), " lignes)"))
    } else {
      list(X = f$X, y = f$y, source = "train", dropped = 0,
           label = "données d'apprentissage")
    }
  })

  met_res <- reactive({
    f <- req(fit_result())
    ev <- met_eval()
    res <- tryCatch(model_metrics(f$model, ev$X, ev$y, f$classes),
                    error = function(e) e)
    if (inherits(res, "error")) validate(paste("Calcul impossible :", conditionMessage(res)))
    res
  })

  output$met_context <- renderUI({
    ev <- met_eval()
    tagList(
      p(strong("Données évaluées : "), ev$label),
      if (ev$source == "train") {
        div(class = "hint", "Attention : chiffres calculés sur les données d'apprentissage, donc optimistes.")
      },
      if (ev$dropped > 0) {
        div(class = "hint", paste(ev$dropped, "ligne(s) avec valeurs manquantes ignorée(s)."))
      }
    )
  })

  output$met_global <- renderUI({
    r <- met_res()
    tagList(
      metric_card("Accuracy (taux de bonne classification)",
                  paste0("= ", fr_pct(r$global[["accuracy"]])), r$comments[["accuracy"]]),
      metric_card("Taux d'erreur",
                  paste0("= ", fr_pct(r$global[["error_rate"]])), r$comments[["error_rate"]])
    )
  })

  output$met_macro <- renderUI({
    r <- met_res()
    tagList(
      metric_card("Précision moyenne", paste0("= ", fr_num(r$global[["precision"]])),
                  r$comments[["precision"]]),
      metric_card("Rappel moyen", paste0("= ", fr_num(r$global[["recall"]])),
                  r$comments[["recall"]]),
      metric_card("F1 moyen", paste0("= ", fr_num(r$global[["f1"]])),
                  r$comments[["f1"]])
    )
  })

  output$met_by_class <- renderUI({
    r <- met_res()
    tagList(lapply(seq_len(nrow(r$per_class)), function(i) {
      row <- r$per_class[i, ]
      cm <- r$class_comments[[row$Classe]]
      tagList(
        div(class = "class-title",
            paste0("Classe « ", row$Classe, " » (", fr_ind(row$Effectif), ")")),
        metric_card("Précision", paste0("= ", fr_num(row$Precision)), cm[["Precision"]]),
        metric_card("Rappel", paste0("= ", fr_num(row$Rappel)), cm[["Rappel"]]),
        metric_card("F1", paste0("= ", fr_num(row$F1)), cm[["F1"]])
      )
    }))
  })

  output$met_class_table <- renderTable({
    pc <- met_res()$per_class
    names(pc) <- c("Classe", "Effectif", "Prédits", "Bien classés",
                   "Précision", "Rappel", "F1")
    pc
  }, digits = 3)

  output$met_confusion <- renderTable(met_res()$confusion, rownames = TRUE)

  output$met_download <- downloadHandler(
    filename = function() "metriques.csv",
    content = function(file) {
      utils::write.csv(met_res()$long, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  # --- Interprétation ---
  int_data <- reactive({
    f <- req(fit_result())
    it <- tryCatch(model_interpretation(f$model), error = function(e) e)
    if (inherits(it, "error")) validate(paste("Interprétation indisponible :", conditionMessage(it)))
    it
  })
  int_importance <- reactive(variable_importance(int_data()))

  output$int_global_text <- renderUI({
    f <- req(fit_result())
    imp <- int_importance()
    s <- f$summ$value
    n <- nrow(imp)
    tagList(
      if (!is.null(s)) p(strong("Variables utilisées : "), paste(s$variables_used, collapse = ", ")),
      if (!is.null(s) && length(s$variables_removed) > 0) {
        p(strong("Variables écartées : "), paste(s$variables_removed, collapse = ", "))
      },
      p(strong("Variable la plus discriminante : "), imp$Variable[1], "."),
      if (n > 1) {
        p(strong("Variable la moins discriminante : "), imp$Variable[n],
          " (importance relative ", fr_pct(imp$Importance_relative[n], 0), ").")
      },
      div(class = "hint", paste("Importance = écart, entre les classes, du coefficient standardisé de la",
                                "variable : plus il est grand, plus la variable sépare les classes."))
    )
  })

  output$int_importance_plot <- renderPlot({
    imp <- int_importance()
    old <- graphics::par(mar = c(4, max(6, 0.6 * max(nchar(imp$Variable))), 2, 1))
    on.exit(graphics::par(old))
    graphics::barplot(rev(100 * imp$Importance_relative), names.arg = rev(imp$Variable),
                      horiz = TRUE, las = 1, col = "#4389C7", xlim = c(0, 100),
                      xlab = "Importance relative (%)",
                      main = "Importance des variables")
  })

  output$int_importance_table <- renderTable({
    imp <- int_importance()
    data.frame(Variable = imp$Variable, Amplitude = imp$Amplitude,
               `Importance relative (%)` = round(100 * imp$Importance_relative, 1),
               check.names = FALSE)
  }, digits = 3)

  output$int_by_class <- renderUI({
    f <- req(fit_result())
    it <- int_data()
    tagList(lapply(f$classes, function(cl) {
      txt <- class_interpretation(it, cl)
      div(class = "metric-card",
          div(class = "class-title", paste0("Classe « ", cl, " »")),
          if (!is.null(txt$up)) p(txt$up),
          if (!is.null(txt$down)) p(txt$down),
          if (!is.null(txt$none)) p(txt$none))
    }))
  })

  output$int_class_plot <- renderPlot({
    it <- int_data()
    imp <- int_importance()
    vars <- imp$Variable                                   # du plus au moins important
    M <- sapply(vars, function(v) {
      x <- it$Centered[it$Variable == v]
      names(x) <- it$Class[it$Variable == v]
      x
    })
    M <- matrix(M, nrow = length(unique(it$Class)),
                dimnames = list(unique(it$Class), vars))
    M <- M[, rev(seq_len(ncol(M))), drop = FALSE]          # le plus important en haut
    old <- graphics::par(mar = c(4, max(6, 0.6 * max(nchar(vars))), 2, 1))
    on.exit(graphics::par(old))
    graphics::barplot(M, beside = TRUE, horiz = TRUE, las = 1,
                      col = grDevices::hcl.colors(nrow(M), "Set 2"),
                      legend.text = rownames(M),
                      args.legend = list(x = "bottomright", bty = "n"),
                      xlab = "Coefficient standardisé centré (positif : pousse vers la classe)",
                      main = "Ce qui caractérise chaque classe")
    graphics::abline(v = 0)
  })

  output$int_table <- renderTable({
    it <- int_data()
    out <- it[order(it$Class, -abs(it$Centered)),
              c("Class", "Variable", "Coefficient", "Standardized_Coefficient", "Centered")]
    names(out) <- c("Classe", "Variable", "Coefficient brut",
                    "Coefficient standardisé", "Coefficient centré")
    out
  }, digits = 4)

  # variables illustratives : moyenne ou tableau croisé par classe prédite
  output$int_illus_box <- renderUI({
    f <- req(fit_result())
    illus <- intersect(f$illus, names(rv$data))
    if (length(illus) == 0) return(NULL)
    step_box("Variables illustratives",
             hint = paste("Ces variables n'ont pas servi à construire le modèle. On les compare",
                          "aux classes prédites sur les données d'apprentissage."),
             selectInput("int_illus_var", "Variable illustrative", choices = illus),
             tableOutput("int_illus_table"))
  })

  output$int_illus_table <- renderTable({
    f <- req(fit_result())
    v <- req(input$int_illus_var)
    validate(need(!is.null(f$pred), "Prédictions indisponibles."))
    idx <- match(rownames(f$X), rownames(rv$data))
    validate(need(!anyNA(idx), "Impossible de relier les lignes aux données d'origine."))
    illustrative_table(rv$data[[v]][idx], f$pred)
  })
}

shinyApp(ui, server)