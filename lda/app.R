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
}

shinyApp(ui, server)