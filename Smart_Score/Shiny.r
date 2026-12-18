# ==== Application shiny ====


# importer(), preparer(), trouver(), apprentissage(), parcourir_arbre(), convertir(), fiabilite(), nb_questions().
# Principe : les réponses sont gardées dans l'ordre ; à chaque clic, parcourir_arbre() est relancé
# avec ces réponses et s'arrête juste avant la question suivante (max_questions = nb de réponses).

library(shiny)

## 1. Outils d'affichage ----
fmt_fr <- function(x, d = 2, sans0 = FALSE) formatC(as.numeric(x), format = "f", digits = d, decimal.mark = ",", drop0trailing = sans0)
# Taux_endettement -> Taux endettement
lisible <- function(v) gsub("[_.]+", " ", v)

# rectangle à coins arrondis
rect_arrondi <- function(x0, y0, x1, y1, r, ...) {
  a <- seq(0, pi / 2, length.out = 10); r <- min(r, (x1 - x0) / 2, (y1 - y0) / 2)
  polygon(c(x1 - r + r * cos(a), x0 + r - r * sin(a), x0 + r - r * cos(a), x1 - r + r * sin(a)),
          c(y1 - r + r * sin(a), y1 - r + r * cos(a), y0 + r - r * sin(a), y0 + r - r * cos(a)), ...)
}

# c(variable, « < seuil ? » ou « = modalité ? »)
texte_coupure <- function(arbre, i) {
  fr <- arbre$frame
  l  <- cumsum(c(1, fr$ncompete + fr$nsurrogate + (fr$var != "<leaf>")))[i]
  s  <- arbre$splits[l, ]; v <- as.character(fr$var[i])
  if (s["ncat"] == -1) return(c(v, paste0("< ", fmt_fr(s["index"], 2, TRUE), " ?")))
  if (s["ncat"] ==  1) return(c(v, paste0(">= ", fmt_fr(s["index"], 2, TRUE), " ?")))
  niv <- attr(arbre, "xlevels")[[v]]
  c(v, paste0("= ", paste(niv[arbre$csplit[s["index"], seq_along(niv)] == 1], collapse = ", "), " ?"))
}

# ligne « Noeud » de parcourir_arbre -> règle lisible
texte_regle <- function(ligne) {
  ligne <- sub("^Noeud [0-9]+ : ", "", ligne)
  m <- regmatches(ligne, regexec("^(.*?) = (.*?) ; seuil = (-?[0-9.]+) (->.*)$", ligne))[[1]]
  # nombre : « = 38,45 < 41,7 »
  if (length(m)) {
    val <- suppressWarnings(as.numeric(m[3]))
    milieu <- if (is.na(val)) "inconnue" else
      paste0(fmt_fr(val, 2, TRUE), if (val < as.numeric(m[4])) " < " else " >= ", fmt_fr(m[4], 2, TRUE))
    return(paste0(m[2], " = ", milieu, " ", m[5]))
  }
  # modalité
  m <- regmatches(ligne, regexec("^(.*?) = (.*)$", ligne))[[1]]
  paste0(m[2], " = ", sub("^NA ", "inconnue ", m[3]))
}

## 2. Arbre : feuilles alignées en bas, Classe / Score / Effectif, branches oui / non, chemin en gras ----
dessiner_arbre <- function(res, chemin) {
  a <- res$arbre; fr <- a$frame; ids <- as.integer(rownames(fr)); niv <- attr(a, "ylevels")
  feuille <- fr$var == "<leaf>"; prof <- floor(log2(ids))
  # feuilles de gauche à droite
  x <- rep(NA, nrow(fr)); x[feuille] <- seq_len(sum(feuille))
  for (d in rev(sort(unique(prof[!feuille])))) for (i in which(!feuille & prof == d))
    # nœud = milieu de ses 2 fils
    x[i] <- mean(x[match(2 * ids[i] + 0:1, ids)])
  # toutes les feuilles sur la même ligne
  y <- ifelse(feuille, -max(prof), -prof)
  nf <- sum(feuille); w <- .46; h <- .3
  cex <- max(.6, min(1.05, 7 / nf))
  par(mar = c(0, 0, 0, 0)); plot.new()
  plot.window(c(.5 - w, nf + .5 + w), c(min(y) - .45, .45))
  # score de la classe scorée
  sc <- fr$yval2[, 1 + length(niv) + match(res$positive, niv)]
  # demi-largeur : feuilles fixes, questions plus larges
  larg <- sapply(seq_along(x), function(i) {
    if (feuille[i]) return(w)
    # nœuds sur la même ligne
    voisins <- abs(x[-i][y[-i] == y[i]] - x[i])
    min(.9, if (length(voisins)) min(voisins) / 2 - .06 else .9)
  })
  # texte réduit s'il dépasse son cadre
  ecrire <- function(x, y, lab, taille, demi, ...) {
    text(x, y, lab, cex = min(taille, taille * 1.8 * demi / strwidth(lab, cex = taille, ...)), ...)
  }
  # branches
  for (i in which(!feuille)) for (k in 0:1) {
    j <- match(2 * ids[i] + k, ids); sur <- ids[j] %in% chemin
    segments(x[i], y[i] - h, x[j], y[j] + h, lwd = if (sur) 5 else 1.5, col = if (sur) "#1f3b57" else "grey60")
    text((x[i] + x[j]) / 2 + if (k == 0) -.15 else .15, (y[i] + y[j]) / 2 + .08, c("oui", "non")[k + 1],
         cex = cex * .85, font = if (sur) 2 else 1, col = if (sur) "#1f3b57" else "grey35")
  }
  # cadres
  for (i in seq_len(nrow(fr))) {
    pos <- sc[i] >= res$seuil; ici <- ids[i] == tail(chemin, 1)
    fond <- if (!feuille[i]) "#edf2f7" else if (pos) "#fed7d7" else "#c6f6d5"
    bord <- if (!feuille[i]) "grey55" else if (pos) "#c53030" else "#2f855a"
    rect_arrondi(x[i] - larg[i], y[i] - h, x[i] + larg[i], y[i] + h, .08, col = fond, border = bord,
                 lwd = if (ici) 4 else 1.5)
    if (feuille[i]) {
      cl <- if (pos) res$positive else setdiff(niv, res$positive)
      ecrire(x[i], y[i] + .15, paste("Classe :", toupper(cl)), cex * .9, w, font = 2, col = bord)
      ecrire(x[i], y[i], paste("Score :", fmt_fr(100 * sc[i]), "%"), cex * .85, w)
      ecrire(x[i], y[i] - .15, paste("Effectif :", fr$n[i]), cex * .85, w)
    } else {
      # variable / condition sur 2 lignes
      q <- texte_coupure(a, i)
      ecrire(x[i], y[i] + .15, q[1], cex * .85, larg[i], font = 2)
      ecrire(x[i], y[i], q[2], cex * .85, larg[i], font = 2)
      ecrire(x[i], y[i] - .15, paste(fr$n[i], "individus"), cex * .8, larg[i])
    }
  }
}

## 3. Barre du score (curseur) : vert à gauche de pi, rouge à droite, neutre près de pi ----
dessiner_barre <- function(score, pi_) {
  par(mar = c(1.4, .6, .2, .6)); plot.new(); plot.window(c(0, 1), c(-1, 1))
  gv <- colorRampPalette(c("#1c4532", "#38a169", "#e2e8f0"))(60)
  gr <- colorRampPalette(c("#e2e8f0", "#e53e3e", "#742a2a"))(60)
  xv <- seq(.02, pi_, length.out = 61); xr <- seq(pi_, .98, length.out = 61)
  rect(xv[-61], -.3, xv[-1] + .002, .3, col = gv, border = NA)
  rect(xr[-61], -.3, xr[-1] + .002, .3, col = gr, border = NA)
  # bouts arrondis
  points(c(.02, .98), c(0, 0), pch = 19, cex = 1.6, col = c(gv[1], gr[60]))
  segments(pi_, -.75, pi_, .75, lwd = 2, col = "grey20")
  mtext(paste0("π ", fmt_fr(100 * pi_, 1), " %"), side = 1, at = pi_, line = .1, cex = .75)
  col <- if (score >= pi_) "#c53030" else "#2f855a"
  # curseur
  points(.02 + .96 * score, 0, pch = 21, cex = 3.4, lwd = 5, col = col, bg = "white")
}

## 4. Interface ----
css <- "
body{background:#fff;font-family:sans-serif}
.bandeau{background:#1f3b57;color:#fff;padding:14px 22px;margin:0 -15px 12px;display:flex;align-items:center}
.bandeau .titre{font-size:22px;font-weight:bold;flex:1}
.etape{display:inline-flex;align-items:center;margin-left:60px;font-size:15px}
.etape b{display:inline-block;width:26px;height:26px;border-radius:13px;text-align:center;line-height:26px;margin-right:8px}
.bloc{background:#f7fafc;border:1px solid #cbd5e0;border-radius:10px;padding:14px;margin-bottom:12px;
  height:calc(100vh - 90px);overflow-y:auto;overflow-x:hidden;display:flex;flex-direction:column}
.bloc h4{color:#1f3b57;font-weight:bold;margin-top:0}
.carte{background:#fff;border:1px solid #cbd5e0;border-radius:10px;padding:12px;margin-top:10px}
.bas{margin-top:auto !important}
.remplit{flex:1;min-height:200px}
#fichier_progress{margin-bottom:0}                                 /* moins de vide sous le fichier */
.form-group{margin-bottom:10px}
.question{border:2px solid #2b6cb0}
.btn,.form-control,.selectize-input{border-radius:8px}
.badge-res{border-radius:10px;color:#fff;text-align:center;padding:16px 6px;font-weight:bold;font-size:18px}
.legende span{display:inline-block;width:14px;height:12px;border-radius:3px;margin:0 4px 0 14px;vertical-align:middle}
"
ui <- fluidPage(
  tags$head(tags$style(HTML(css))),
  div(class = "bandeau", span(class = "titre", "SMART-SCORE  -  Questionnaire adaptatif"), uiOutput("etapes", inline = TRUE)),
  fluidRow(
    column(3, div(class = "bloc", h4("1. Modèle"),
                  fileInput("fichier", "Fichier de données (CSV, Excel)", buttonLabel = "Parcourir", placeholder = "aucun fichier"),
                  selectInput("cible", "Variable cible", choices = NULL),
                  selectInput("groupe", "Groupe cible (classe scorée)", choices = NULL),
                  radioButtons("methode", "Méthode", c("1 Pertinence : CART" = 1, "2 Temps : nb max de questions" = 2,
                                                       "3 Confiance : nb min par feuille" = 3)),
                  conditionalPanel("input.methode == 2", numericInput("nquest", "Nombre max de questions", 5, 1, 30)),
                  conditionalPanel("input.methode == 3", numericInput("nind", "Nombre min d'individus par feuille", 10, 1)),
                  tags$b("Options d'arrêt (facultatif)"),
                  fluidRow(column(6, numericInput("purete", "Pureté (%)", 100, 50, 100)),
                           column(6, numericInput("nmin", "Effectif min", 0, 0))),
                  actionButton("construire", "Construire l'arbre", class = "btn-primary", width = "100%"),
                  div(class = "carte", tags$b("Importance des variables", style = "color:#1f3b57"),
                      plotOutput("importance", height = "auto")),
                  div(class = "carte bas", tags$b("Arbre construit", style = "color:#1f3b57"), uiOutput("infos"))
    )),
    column(4, div(class = "bloc", h4("2. Questionnaire"),
                  # manuel ou fichier de l'individu
                  selectInput("mode", "Informations sur l'individu",
                              c("Manuelle : aucune information" = "manuel", "Parcourir : fichier de l'individu" = "fichier")),
                  conditionalPanel("input.mode == 'fichier'",
                                   fileInput("fichier_indiv", NULL, buttonLabel = "Parcourir", placeholder = "fichier de l'individu"),
                                   uiOutput("choix_ligne")),
                  uiOutput("progression"),
                  div(class = "carte question", uiOutput("question"),
                      fluidRow(column(4, actionButton("retour", "< Retour", width = "100%")),
                               column(4, actionButton("valider", "Valider >", class = "btn-primary", width = "100%")),
                               column(4, actionButton("recommencer", "Recommencer", width = "100%", style = "color:#c53030;border-color:#c53030")))),
                  tags$b("Règles activées", style = "display:block;margin-top:14px;color:#1f3b57"),
                  div(class = "carte remplit", uiOutput("regles")),
                  # cadre du résultat (couleur)
                  uiOutput("cadre", class = "bas"),
                  # contenu fixe : la barre reste visible
                  div(id = "resultat", style = "margin-top:-12px;padding:0 12px 12px",
                      fluidRow(column(4, uiOutput("badge")),
                               column(8, uiOutput("score"), plotOutput("barre", height = "55px"), uiOutput("details")))),
                  # phrase pour un non-statisticien
                  uiOutput("conclusion")
    )),
    column(5, div(class = "bloc", h4("Arbre et chemin emprunté"),
                  div(class = "remplit", plotOutput("arbre", height = "100%")),
                  div(class = "carte legende bas", HTML(paste0(
                    "<span style='background:#fed7d7;border:1px solid #c53030'></span>OUI (classe scorée)",
                    "<span style='background:#c6f6d5;border:1px solid #2f855a'></span>NON",
                    "<span style='background:#edf2f7;border:1px solid grey'></span>Question",
                    "<span style='background:#1f3b57;height:4px'></span>Chemin (cadre épais = position)")))
    ))
  )
)

## 5. Serveur ----
server <- function(input, output, session) {
  rv <- reactiveValues(brut = NULL, data = NULL, res = NULL, reps = character(), msg = NULL, indiv = NULL)
  
  # import (étape 1)
  observeEvent(input$fichier, {
    rv$brut <- importer(input$fichier$datapath)
    updateSelectInput(session, "cible", choices = names(rv$brut), selected = tail(names(rv$brut), 1))
  })
  # modalités de la cible
  observeEvent(input$cible, {
    req(rv$brut, input$cible %in% names(rv$brut))
    m <- sort(unique(na.omit(as.character(rv$brut[[input$cible]]))))
    updateSelectInput(session, "groupe", choices = m, selected = tail(m, 1))
  })
  
  # préparation + apprentissage (étapes 1-2)
  observeEvent(input$construire, {
    req(rv$brut, input$cible, input$groupe)
    tryCatch(withCallingHandlers({
      d <- preparer(rv$brut, cible = input$cible, groupe_cible = input$groupe)
      cb <- trouver(d, input$cible)
      withProgress(message = "Validation croisée en cours...", {
        rv$res <- apprentissage(d, cb, methode = as.integer(input$methode), nquest = input$nquest,
                                nind = input$nind, groupe_cible = input$groupe, graphique = FALSE)
      })
      rv$data <- d; rv$reps <- character(); rv$msg <- NULL
    }, warning = function(w) { showNotification(conditionMessage(w), type = "warning"); invokeRestart("muffleWarning") },
    message = function(m) invokeRestart("muffleMessage")),
    error = function(e) showNotification(conditionMessage(e), type = "error", duration = NULL))
  })
  
  # rejoue les réponses (étape 3)
  etat <- reactive({
    req(rv$res)
    reps <- rv$reps; k <- 0
    lire <- function(p) if (grepl("Confirmer", p)) "o" else { k <<- k + 1; reps[k] }
    journal <- capture.output(s <- parcourir_arbre(rv$res, rv$data, indiv = indiv(), max_questions = length(reps),
                                                   purete = if (input$purete >= 100) 1.01 else input$purete / 100,
                                                   nmin = input$nmin, lire = lire))
    fr <- rv$res$arbre$frame; i <- match(tail(s$chemin, 1), as.integer(rownames(fr)))
    s$fini     <- s$arret != "max de questions"
    s$variable <- if (!s$fini) as.character(fr$var[i])
    s$n        <- fr$n[i]
    s$total    <- s$questions + if (s$fini) 0 else nb_questions(rv$res$arbre, tail(s$chemin, 1), s$reponses)
    s$regles   <- vapply(grep("^Noeud", journal, value = TRUE), texte_regle, "", USE.NAMES = FALSE)
    s
  })
  
  # 1 Modèle, 2 Questionnaire, 3 Résultat
  output$etapes <- renderUI({
    fait <- c(!is.null(rv$res), !is.null(rv$res) && etat()$fini, !is.null(rv$res) && etat()$fini)
    en_cours <- c(is.null(rv$res), !is.null(rv$res) && !etat()$fini, FALSE)
    lapply(1:3, function(k) span(class = "etape",
                                 tags$b(k, style = sprintf("background:%s", if (fait[k]) "#38a169" else if (en_cours[k]) "#2b6cb0" else "#a0aec0")),
                                 c("Modèle", "Questionnaire", "Résultat")[k]))
  })
  output$infos <- renderUI({
    req(rv$res); ch <- rv$res$choix
    HTML(paste0("Feuilles : ", ch$feuilles, "<br>Questions max : ", ch$questions,
                "<br>Erreur équilibrée (VC) : ", fmt_fr(ch$erreur, 3), "<br>Seuil π : ", fmt_fr(100 * rv$res$seuil, 1),
                " %<br>Individus : ", nrow(rv$data)))
  })
  # toutes les variables explicatives
  nb_var <- reactive(if (is.null(rv$res)) 1 else ncol(rv$data) - 1)
  # part de chaque variable dans l'arbre (rpart)
  output$importance <- renderPlot({
    req(rv$res)
    vars <- setdiff(names(rv$data), rv$res$cible)
    # 0 % si la variable n'est pas utilisée
    imp  <- setNames(rep(0, length(vars)), vars)
    vi   <- rv$res$arbre$variable.importance
    if (length(vi)) imp[names(vi)] <- 100 * vi / sum(vi)
    imp  <- sort(imp)
    par(mar = c(.5, 11, .5, 3.5), las = 1)
    b <- barplot(imp, horiz = TRUE, names.arg = lisible(names(imp)), col = "#2b6cb0", border = NA,
                 xlim = c(0, max(imp, 1) * 1.25), cex.names = .85, axes = FALSE)
    text(imp, b, paste0(fmt_fr(imp, 1), " %"), pos = 4, cex = .8, xpd = TRUE)
    # hauteur selon le nombre de variables
  }, height = function() 16 + 19 * nb_var())
  output$progression <- renderUI({
    s <- etat(); if (s$fini) return(p("Questionnaire terminé (", s$arret, ")."))
    k <- s$questions + 1
    div(p(sprintf("Question %d sur %d au maximum", k, s$total)),
        div(style = "background:#e2e8f0;border-radius:6px;height:12px",
            div(style = sprintf("background:#2b6cb0;border-radius:6px;height:12px;width:%.0f%%", 100 * (k - 1) / s$total))))
  })
  output$question <- renderUI({
    s <- etat()
    # fichier complet : aucune question posée
    if (s$fini && !length(rv$reps))
      return(p(style = "color:#2f855a", "Toutes les réponses utiles viennent du fichier : aucune question à poser."))
    # terminé : la dernière question reste affichée
    v <- if (s$fini) tail(names(s$reponses), 1) else s$variable
    if (!length(v)) return(p("Aucune question à poser."))
    x <- rv$data[[v]]; dernier <- if (s$fini) tail(rv$reps, 1) else NULL
    tagList(h4(paste(lisible(v), "?"), style = "font-weight:bold"),
            if (is.factor(x)) radioButtons("reponse", NULL, levels(x), selected = if (!is.null(dernier)) convertir(dernier, x))
            else tagList(p(style = "color:grey", "Valeurs observées : de ", fmt_fr(min(x, na.rm = TRUE), 2, TRUE), " à ", fmt_fr(max(x, na.rm = TRUE), 2, TRUE)),
                         textInput("reponse", NULL, value = if (!is.null(dernier) && dernier != "?") dernier else "", placeholder = "ex. 38,45")),
            checkboxInput("nsp", "Je ne sais pas", value = identical(dernier, "?")),
            if (s$fini) p(style = "color:#2f855a", "Questionnaire terminé : « < Retour » pour modifier la réponse, « Recommencer » pour un autre individu."),
            if (!is.null(rv$msg)) p(style = "color:#c53030", rv$msg))
  })
  output$regles <- renderUI({
    s <- etat(); if (!length(s$regles)) return(p(style = "color:grey", "Aucune règle pour l'instant."))
    HTML(paste0(seq_along(s$regles), ".  ", s$regles, collapse = "<br><br>"))
  })
  
  # même contrôle que poser_question()
  observeEvent(input$valider, {
    s <- etat(); req(!s$fini)
    x <- rv$data[[s$variable]]
    if (isTRUE(input$nsp)) { rv$reps <- c(rv$reps, "?"); rv$msg <- NULL; return() }
    val <- convertir(input$reponse, x)
    if (is.na(val)) { rv$msg <- "Réponse invalide, recommencez."; return() }
    if (is.numeric(x) && all(x == round(x), na.rm = TRUE) && val != round(val)) { rv$msg <- "Un nombre entier est attendu."; return() }
    rv$msg <- NULL
    if (is.numeric(x) && (val < min(x, na.rm = TRUE) || val > max(x, na.rm = TRUE)))
      showNotification(paste(input$reponse, "est hors des valeurs observées : réponse gardée."), type = "warning")
    rv$reps <- c(rv$reps, as.character(input$reponse))
  })
  observeEvent(input$retour, { rv$reps <- head(rv$reps, -1); rv$msg <- NULL })
  observeEvent(input$recommencer, { rv$reps <- character(); rv$msg <- NULL })
  
  # --- Option « Parcourir » : réponses déjà connues lues dans le fichier de l'individu ---
  # lecture du fichier (même importer() que la base)
  observeEvent(input$fichier_indiv, {
    rv$indiv <- tryCatch(importer(input$fichier_indiv$datapath),
                         error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    # nouvel individu : on recommence
    rv$reps <- character(); rv$msg <- NULL
  })
  # plusieurs lignes : choisir l'individu
  output$choix_ligne <- renderUI({
    req(rv$indiv, nrow(rv$indiv) > 1)
    selectInput("ligne", "Individu (ligne du fichier)", seq_len(nrow(rv$indiv)))
  })
  observeEvent(list(input$mode, input$ligne), { rv$reps <- character(); rv$msg <- NULL },
               # changement d'option ou de ligne : on recommence
               ignoreInit = TRUE)
  # individu utilisé (NULL en mode manuel)
  indiv <- reactive({
    if (input$mode != "fichier" || is.null(rv$indiv)) return(NULL)
    k <- if (nrow(rv$indiv) > 1) as.integer(req(input$ligne)) else 1
    # la cible du fichier est ignorée
    rv$indiv[k, setdiff(names(rv$indiv), rv$res$cible), drop = FALSE]
  })
  
  couleur <- reactive(if (etat()$classe == rv$res$positive) "#c53030" else "#2f855a")
  # cadre du résultat : rouge ou vert
  output$cadre <- renderUI(tags$style(HTML(sprintf(
    "#resultat{border:2.5px solid %s;border-radius:10px;background:#fff;padding-top:14px !important;margin-top:10px !important}", couleur()))))
  output$badge <- renderUI({ s <- etat()
  div(class = "badge-res", style = sprintf("background:%s", couleur()), toupper(lisible(rv$res$cible)), br(), br(), s$classe) })
  output$score <- renderUI(tags$b(paste0("Score : ", fmt_fr(100 * etat()$score), " %"), style = "font-size:17px"))
  output$barre <- renderPlot({ s <- etat(); dessiner_barre(s$score, rv$res$seuil) })
  output$details <- renderUI({
    s <- etat(); ic <- wilson(s$n, s$score)
    niveau <- c(elevee = "élevée", moyenne = "moyenne", faible = "faible")[fiabilite(s$n, s$score, rv$res$seuil)]
    tagList(p(sprintf("Effectif : %d", as.integer(s$effectifs[s$classe]))),
            p(sprintf("Fiabilité : %s", niveau)),
            p(sprintf("Intervalle de Wilson 95 %% : [%s ; %s] %%", fmt_fr(100 * ic["bas"]), fmt_fr(100 * ic["haut"]))))
  })
  # Conclusion en une phrase : affichée seulement quand le questionnaire est terminé
  output$conclusion <- renderUI({
    s <- etat(); res <- rv$res; g <- res$positive
    # questionnaire pas encore terminé : pas de conclusion
    if (!s$fini) return(NULL)
    # pourcentages : chez les individus semblables (score) et dans toute la base (π)
    pct <- function(x) paste0(fmt_fr(100 * x, 1, TRUE), " %")
    a <- pct(s$score); b <- pct(res$seuil)
    # rapport entre les deux
    r <- s$score / res$seuil
    # comparaison adaptée au résultat
    comp <- if (s$score == 0) sprintf("aucun des %d individus qui lui ressemblent n'est « %s », alors que la moyenne de la base est de %s", s$n, g, b)
    else if (a == b) sprintf("%s des %d individus qui lui ressemblent sont « %s », exactement comme la moyenne de la base", a, s$n, g)
    else if (abs(r - 1) < 0.05) sprintf("%s des %d individus qui lui ressemblent sont « %s », un taux très proche de la moyenne de la base (%s)", a, s$n, g, b)
    else if (r > 1) sprintf("%s des %d individus qui lui ressemblent sont « %s », soit %s fois plus que la moyenne de la base (%s)", a, s$n, g, fmt_fr(r, 1, TRUE), b)
    else sprintf("seulement %s des %d individus qui lui ressemblent sont « %s », soit %s fois moins que la moyenne de la base (%s)", a, s$n, g, fmt_fr(1 / r, 1, TRUE), b)
    # confiance selon la fiabilité (effectif et intervalle de Wilson)
    confiance <- c(elevee = "élevée", moyenne = "moyenne", faible = "faible")[fiabilite(s$n, s$score, res$seuil)]
    p(style = "margin-top:10px;padding:10px 12px;background:#fff;border-left:4px solid #1f3b57;border-radius:6px",
      sprintf("Cet individu est classé « %s » pour la variable %s : %s. Confiance %s.",
              s$classe, lisible(res$cible), comp, confiance))
  })
  output$arbre <- renderPlot({ s <- etat(); dessiner_arbre(rv$res, s$chemin) })
}

shinyApp(ui, server)
