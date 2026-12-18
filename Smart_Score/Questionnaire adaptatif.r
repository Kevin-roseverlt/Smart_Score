# SMART-SCORE ====
# Transforme un arbre de classification (rpart) en questionnaire adaptatif :
# étape 1 préparation des données, étape 2 construction de l'arbre,
# étape 3 arbre -> questions, étape 4 parcours de l'arbre, étape 5 tout en un.


## ==== ÉTAPE 1 : Préparation des données ====

### --- Outils -----------------------------------------------------------

# cle() : simplifie un texte pour comparer deux écritures.
# Retire accents (iconv), signes et espaces (gsub), met en minuscules (tolower).
cle <- function(x) tolower(gsub("[^[:alnum:]]", "", iconv(x, to = "ASCII//TRANSLIT")))

# hors() : repère les valeurs très extrêmes d'une variable numérique.
# Renvoie TRUE/FALSE pour chaque valeur (TRUE = valeur suspecte).
# repère les valeurs très extrêmes
hors <- function(x) {
  # Variable à 2 valeurs (0/1) : pas de valeur extrême possible
  if (length(unique(na.omit(x))) <= 2) return(rep(FALSE, length(x)))
  # Q1 et Q3 : 25 % et 75 % des valeurs sont en dessous
  q <- quantile(x, c(.25, .75), na.rm = TRUE)
  # Si Q1 = Q3 (presque toutes les valeurs identiques) : est suspecte une valeur rare (< 1 %)
  if (diff(q) == 0) { t <- table(x); return(x %in% as.numeric(names(t)[t / sum(t) < 0.01])) }
  # Sinon : suspecte si elle sort de [Q1 - 3 IQR ; Q3 + 3 IQR] (IQR = Q3 - Q1)
  x < q[1] - 3 * diff(q) | x > q[2] + 3 * diff(q)
}

# trouver() : retrouve le vrai nom de la cible sans tenir compte des majuscules.
# retrouve la cible sans tenir compte des majuscules
trouver <- function(d, cible) {
  # Colonne(s) dont le nom en minuscules est égal à la cible en minuscules
  n <- names(d)[tolower(names(d)) == tolower(cible)]
  # Aucune ou plusieurs colonnes trouvées : erreur avec la liste des colonnes
  if (length(n) != 1) stop("Cible '", cible, "' absente. Colonnes : ", paste(names(d), collapse = ", "))
  n
}

# noter() : ajoute une ligne au journal des transformations (étape, variable, détail).
# Le journal est rangé dans l'attribut "journal" de la base : il voyage avec elle.
noter <- function(d, etape, var, detail) {
  attr(d, "journal") <- rbind(attr(d, "journal"), data.frame(etape, var, detail))
  d
}



### 1. Importation ----

# importer() : lit un fichier quel que soit son format et renvoie un data.frame
importer <- function(fichier) {
  # Extension du fichier : elle décide de la fonction de lecture
  ext <- tolower(tools::file_ext(fichier))
  # lecture selon le format
  d <- switch(ext,
              xlsx = , xls = readxl::read_excel(fichier, na = c("", "NA", "?")),
              rds = readRDS(fichier),
              sav = haven::as_factor(haven::read_sav(fichier)),
              dta = haven::as_factor(haven::read_dta(fichier)),
              sas7bdat = haven::read_sas(fichier),
              json = jsonlite::fromJSON(fichier),
              {
                # Fichier texte (csv, txt, tsv) : on lit la 1re ligne pour deviner le séparateur
                entete <- readLines(fichier, n = 1, warn = FALSE)
                # séparateur
                sep <- if (grepl("\t", entete)) "\t" else if (grepl(";", entete)) ";" else ","
                # Séparateur ";" = fichier français : la virgule est le séparateur décimal
                read.csv(fichier, sep = sep, dec = if (sep == ";") "," else ".",
                         # UTF-8 ; texte gardé en texte
                         fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE,
                         # vides -> NA ; sans espaces
                         na.strings = c("", "NA", "?"), strip.white = TRUE)
              })
  # Même format pour tous les fichiers : un data.frame
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  # Pour chaque colonne : facteurs -> texte, espaces retirés, "", "NA", "?" -> NA
  d[] <- lapply(d, function(x) {
    # facteurs -> texte
    if (is.factor(x)) x <- as.character(x)
    # sans espaces ; vides -> NA
    if (is.character(x)) { x <- trimws(x); x[x %in% c("", "NA", "?")] <- NA }
    x })
  # Noms de colonnes utilisables dans R (espaces remplacés par des points, pas de doublon)
  names(d) <- make.names(trimws(names(d)), unique = TRUE)
  # renvoie Anydata
  d
}



### 2. Préparation  ----

# preparer() : nettoie la base sans imputer les NA (gérés plus tard par rpart :
# variable de substitution ou branche majoritaire) et sans supprimer les valeurs extrêmes.
 #(pas d'imputation : variable de substitution ou la branche majoritaire. valeurs extrêmes : gardées)
preparer <- function(Anydata, cible, groupe_cible = NULL, ordres = NULL,
                     # ordres : variables ordinales
                     seuil_rare = 0.05, max_modalites = 30) {
  
  # Contrôles d'entrée : bon type, assez de lignes, noms de colonnes uniques
  if (!is.data.frame(Anydata)) stop("Anydata doit être un data.frame.")
  if (nrow(Anydata) < 10) stop("Moins de 10 lignes (", nrow(Anydata), ").")
  if (anyDuplicated(names(Anydata))) stop("Noms de colonnes en double.")
  # Nom exact de la cible (on garde la saisie pour le journal)
  saisie <- cible; cible <- trouver(Anydata, cible)
  # Liste des variables explicatives de départ (pour le rapport final)
  depart <- setdiff(names(Anydata), cible)
  
  # Individus sans cible : on ne peut pas apprendre sur eux, ils sont retirés
  attr(Anydata, "journal") <- NULL
  if (saisie != cible) Anydata <- noter(Anydata, "cible renommée", saisie, cible)
  # Listes qui mémorisent les règles appliquées (pour un nouvel individu)
  unite <- list(); codes <- list(); autres <- list()
  sans <- is.na(Anydata[[cible]])
  Anydata <- Anydata[!sans, ]
  if (any(sans)) Anydata <- noter(Anydata, "sans cible retirés", cible, sum(sans))
  
  # Nettoyage des colonnes texte (une colonne à la fois)
  for (v in names(Anydata)) {
    x <- Anydata[[v]]
    # Vraie date (lue depuis Excel) : retirée, une date ne se traite pas comme une question
    if (inherits(x, c("Date", "POSIXt")) && v != cible) {
      # retire la colonne
      Anydata[[v]] <- NULL
      # journal
      Anydata <- noter(Anydata, "variable retirée", v, "date (à traiter à part)")
      next
    }
    # Les colonnes déjà numériques n'ont pas besoin de ce nettoyage
    if (!is.character(x)) next
    # Date écrite en texte (jj/mm/aaaa ou aaaa-mm-jj) : retirée aussi
    if (v != cible && all(grepl("^[0-9]{1,4}[/.-][0-9]{1,2}[/.-][0-9]{1,4}$", na.omit(x)))) {
      # retire la colonne
      Anydata[[v]] <- NULL
      # journal
      Anydata <- noter(Anydata, "variable retirée", v, "date (à traiter à part)")
      # colonne suivante
      next
    }
    
    # Harmonisation des écritures : "OUI", "oui", "Oui" -> la forme la plus fréquente
    t <- sort(table(x), decreasing = TRUE)
    # écriture de référence
    ref <- names(t)[match(cle(names(t)), cle(names(t)))]
    if (any(ref != names(t))) {
      # harmonise
      x <- ref[match(x, names(t))]
      # journal
      Anydata <- noter(Anydata, "écritures harmonisées", v, paste(names(t)[ref != names(t)], collapse = ", "))
    }
    
    # Nombre suivi d'une unité ("12 kg") : si une seule unité dans la colonne, on garde le nombre
    m <- regmatches(x, regexec("^(-?[0-9]+[.,]?[0-9]*) *([^0-9 ].*)$", x))
    unites <- unique(sapply(m[!is.na(x)], `[`, 3))
    if (length(unites) == 1 && !is.na(unites)) {
      x <- as.numeric(sub(",", ".", sapply(m, `[`, 2)))
      unite[[v]] <- unites
      # journal
      Anydata <- noter(Anydata, "unité retirée", v, unites)
    }
    
    # Essai de conversion en nombre (virgule décimale acceptée) ; NA si ce n'est pas un nombre
    num <- suppressWarnings(as.numeric(sub(",", ".", x)))
    # Nombres rares (< 1 %) dans une colonne de mots : probablement des erreurs de saisie
    t <- table(x); cd <- names(t)[!is.na(suppressWarnings(as.numeric(sub(",", ".", names(t))))) & t / sum(t) < 0.01]
    # colonne surtout de mots ?
    if (v != cible && mean(is.na(num[!is.na(x)])) > 0.5 && length(cd)) {
      # -> NA (erreur, pas une modalité)
      num[x %in% cd] <- NA; x[x %in% cd] <- NA
      # mémorise
      codes[[v]] <- cd
      # journal
      Anydata <- noter(Anydata, "nombre dans du texte -> NA", v, paste(cd, collapse = ", "))
    }
    # Texte rare (< 1 %) dans une colonne de nombres (ex. "o" au lieu de 0) : mis en NA
    tx <- table(x[is.na(num) & !is.na(x)])
    # colonne surtout de nombres + texte rare ?
    if (v != cible && length(tx) && mean(is.na(num[!is.na(x)])) < 0.5 && all(tx / sum(!is.na(x)) < 0.01)) {
      # -> NA (erreur, la colonne reste numérique)
      x[x %in% names(tx)] <- NA
      # journal
      Anydata <- noter(Anydata, "texte dans des nombres -> NA", v, paste(names(tx), collapse = ", "))
    }
    # Type final : que des nombres -> numérique ; sinon -> facteur (la cible est toujours un facteur)
    Anydata[[v]] <- if (v != cible && all(!is.na(num[!is.na(x)]))) num else factor(x)
  }
  
  # Variables explicatives (contrôles par variable)
  for (v in setdiff(names(Anydata), cible)) {
    x <- Anydata[[v]]
    
    # Variable presque constante (IQR nul) : une valeur rare présente une seule fois = erreur -> NA
    if (is.numeric(x) && IQR(x, na.rm = TRUE) == 0)
      # valeurs rares
      for (cd in unique(x[which(hors(x))]))
        # seule (erreur unique) ?
        if (sum(x == cd, na.rm = TRUE) == 1) {
          Anydata[[v]][which(x == cd)] <- NA
          # mémorise
          codes[[v]] <- c(codes[[v]], cd)
          # journal
          Anydata <- noter(Anydata, "valeur isolée -> NA", v, cd)
        }
    # Codes de valeur manquante (99, 999…) : très extrêmes, faits de 9 et répétés -> NA
    if (is.numeric(x)) for (cd in unique(x[which(hors(x))]))
      # que des 9 (99, 999…) et répété ?
      if (grepl("^-?9{2,}$", cd) && sum(x == cd, na.rm = TRUE) >= 2) {
        # -> NA
        Anydata[[v]][which(x == cd)] <- NA
        # mémorise le code
        codes[[v]] <- c(codes[[v]], cd)
        # journal
        Anydata <- noter(Anydata, "code -> NA", v, cd)
      }
    
    # Variable inutile pour l'arbre : vide, constante, ou identifiant (une valeur différente par individu)
    k <- length(unique(na.omit(x)))
    # constante ou identifiant
    if (k < 2 || (k == sum(!is.na(x)) && (is.factor(x) || all(x == round(x), na.rm = TRUE)))) {
      # retire la variable
      Anydata[[v]] <- NULL
      # journal
      Anydata <- noter(Anydata, "variable retirée", v, if (k == 0) "vide (100 % NA)" else if (k < 2) "constante" else "identifiant")
      # variable suivante
      next
    }
    
    # Faute d'orthographe possible : deux modalités proches (distance de Levenshtein
    # relative <= 0,3) dont l'une est rare. Seulement signalée dans le journal, pas corrigée.
    # faute d'orthographe ? (pas au-delà de 30 modalités)
    if (is.factor(x) && nlevels(x) >= 2 && nlevels(x) <= max_modalites) {
      t <- table(x); k <- cle(names(t))
      d <- adist(k) / outer(nchar(k), nchar(k), pmax)
      # paires proches
      for (ij in asplit(which(d > 0 & d <= 0.3 & upper.tri(d), arr.ind = TRUE), 1))
        # l'une est rare ?
        if (min(t[ij]) / sum(t) < seuil_rare)
          # signalement
          Anydata <- noter(Anydata, "faute possible", v, paste(names(t)[ij], collapse = " ~ "))
    }
    
    # Regroupement : modalités rares (< 5 %) ou trop nombreuses (> 30) rangées dans "Autres"
    # (sauf variables ordinales, dont l'ordre doit être gardé)
    if (is.factor(x) && !v %in% names(ordres)) {
      # modalités triées
      t <- sort(table(x), decreasing = TRUE)
      # trop nombreuses ou rares
      grp <- if (length(t) > max_modalites) names(t)[-(1:(max_modalites - 1))] else names(t)[t / sum(t) < seuil_rare]
      # au moins 2, pas toutes
      if (length(grp) >= 2 && length(grp) < length(t)) {
        # -> "Autres"
        levels(Anydata[[v]])[levels(x) %in% grp] <- "Autres"
        # mémorise le regroupement
        autres[[v]] <- grp
        # journal
        Anydata <- noter(Anydata, "regroupées dans Autres", v, paste(length(grp), "modalités"))
      }
    }
  }
  
  # Variables ordinales : on impose l'ordre donné par l'utilisateur (ex. faible < moyen < fort)
  for (v in names(ordres)) {
    # absente ou imprévue ?
    if (!v %in% names(Anydata) || !all(levels(Anydata[[v]]) %in% ordres[[v]])) {
      # journal
      Anydata <- noter(Anydata, "ordre ignoré", v, "absente ou modalité imprévue")
      # suivante
      next
    }
    # facteur ordonné
    Anydata[[v]] <- factor(Anydata[[v]], levels = ordres[[v]], ordered = TRUE)
    # journal
    Anydata <- noter(Anydata, "ordre", v, paste(ordres[[v]], collapse = " < "))
  }
  
  # Cible : une 3e classe très rare (< 1 %) est vue comme une erreur de saisie et retirée
  t <- table(Anydata[[cible]]); rares <- names(t)[t / sum(t) < 0.01]
  # 3e classe rare = erreur de saisie ?
  if (length(t) > 2 && length(rares)) {
    # garde le journal
    j <- attr(Anydata, "journal")
    # supprime ces individus
    Anydata <- Anydata[!Anydata[[cible]] %in% rares, ]
    # remet le journal
    attr(Anydata, "journal") <- j
    # journal
    Anydata <- noter(Anydata, "classe rare de la cible supprimée", cible, paste0(rares, " (", t[rares], ")", collapse = ", "))
  }
  # La cible doit être binaire, avec au moins 5 individus par classe
  Anydata[[cible]] <- droplevels(factor(Anydata[[cible]]))
  # effectifs par classe
  eff <- table(Anydata[[cible]])
  if (length(eff) != 2) stop("Cible non binaire : ", paste(names(eff), collapse = ", "))
  # minimum 5
  if (min(eff) < 5) stop("Une classe a moins de 5 individus.")
  # Avertissement si une classe est très minoritaire (< 10 %)
  if (min(eff) / sum(eff) < 0.10) warning("Classe minoritaire < 10 %.")
  
  # Groupe cible = classe dont on donne le score (par défaut : la classe minoritaire)
  if (is.null(groupe_cible) && eff[1] == eff[2]) stop("Classes égales : précise groupe_cible parmi ", paste(names(eff), collapse = ", "))
  # défaut : minoritaire
  if (is.null(groupe_cible)) groupe_cible <- names(which.min(eff))
  # valide ?
  if (!groupe_cible %in% names(eff)) stop("groupe_cible parmi : ", paste(names(eff), collapse = ", "))
  # mémorisé
  attr(Anydata, "groupe_cible") <- groupe_cible
  
  # Rapport par variable : type, % de NA, nombre de modalités, gardée ou écartée (et pourquoi)
  j <- attr(Anydata, "journal")
  # motifs de retrait
  motif <- if (is.null(j)) character(0) else setNames(j$detail, j$var)[j$etape == "variable retirée"]
  # tableau
  attr(Anydata, "rapport") <- data.frame(
    # nom
    variable  = depart,
    # type
    type      = sapply(depart, function(v) { x <- Anydata[[v]]; if (is.null(x)) "-" else if (is.ordered(x)) "ordinale" else if (is.numeric(x)) "numérique" else "qualitative" }),
    # % NA
    pct_NA    = sapply(depart, function(v) if (is.null(Anydata[[v]])) NA else round(100 * mean(is.na(Anydata[[v]])), 1)),
    # nb modalités
    modalites = sapply(depart, function(v) if (is.factor(Anydata[[v]])) nlevels(Anydata[[v]]) else NA),
    # gardée / écartée
    statut    = ifelse(depart %in% names(Anydata), "gardée", paste("écartée :", motif[depart])),
    # sans numéros
    row.names = NULL)
  
  # Règles mémorisées : une fiche par variable, pour préparer un nouvel individu de la même façon
  attr(Anydata, "regles") <- lapply(setNames(nm = setdiff(names(Anydata), cible)), function(v) list(
    type   = if (is.ordered(Anydata[[v]])) "ordinale" else if (is.numeric(Anydata[[v]])) "nombre" else "qualitative",
    # modalités connues
    niveaux = levels(Anydata[[v]]),
    autres = autres[[v]],
    unite  = unite[[v]],
    codes  = codes[[v]]))
  # renvoie la base préparée
  Anydata
}



### 2 bis. Apllication des règle à un nouvel individu (ou une nouvelle base) ---
# Même préparation que la base d'apprentissage ; une valeur invalide -> NA (question posée plus tard)

# appliquer_regles() : applique à un nouvel individu les règles mémorisées par preparer()
# (unités, codes 999, écritures, regroupement "Autres") pour qu'il soit lu comme la base.
# regles = attr(Anydata, "regles")
appliquer_regles <- function(indiv, regles) {
  # liste ou tableau -> tableau
  indiv <- as.data.frame(indiv, stringsAsFactors = FALSE)
  # Colonnes de l'individu que le modèle n'utilise pas : signalées puis ignorées
  inconnues <- setdiff(names(indiv), names(regles))
  if (length(inconnues)) message("Ignorées : ", paste(inconnues, collapse = ", "))
  # tableau résultat vide
  sortie <- data.frame(row.names = seq_len(nrow(indiv)))
  # chaque variable du modèle
  for (v in names(regles)) {
    # sa fiche de règles
    r <- regles[[v]]
    # Valeur de l'individu en texte (NA si la variable est absente)
    x <- if (v %in% names(indiv)) trimws(as.character(indiv[[v]])) else rep(NA, nrow(indiv))
    # vides et codes -> NA
    x[x %in% c("", "NA", "?") | x %in% r$codes] <- NA
    # Variable numérique : unité retirée, texte -> nombre, codes 999 -> NA
    if (r$type == "nombre") {
      # retire l'unité
      if (!is.null(r$unite)) x <- sub(paste0(" *", r$unite, "$"), "", x)
      # texte -> nombre
      y <- suppressWarnings(as.numeric(sub(",", ".", x)))
      # codes 999 -> NA
      y[y %in% r$codes] <- NA
    } else {
      # Variable qualitative : écriture harmonisée, modalité regroupée -> "Autres", mêmes niveaux que la base
      y <- r$niveaux[match(cle(x), cle(r$niveaux))]
      y[is.na(y) & cle(x) %in% cle(r$autres)] <- "Autres"
      y <- factor(y, levels = r$niveaux, ordered = r$type == "ordinale")
    }
    # Valeur fournie mais non reconnue : mise en NA, la question sera posée pendant le questionnaire
    bad <- !is.na(x) & is.na(y)
    if (any(bad)) message(v, " : valeur invalide -> NA (question posée) : ", paste(x[bad], collapse = ", "))
    # range la variable
    sortie[[v]] <- y
  }
  # individu préparé
  sortie
}



### 3. Vérification  ----
# (signale, ne corrige pas)

# verifier() : contrôle qualité de la base préparée. Affiche le journal, les valeurs
# très extrêmes, les % de NA, le rapport par variable et les effectifs de la cible.
# Anydata préparée
verifier <- function(Anydata, cible) {
  cible <- trouver(Anydata, cible)
  # Journal : toutes les transformations faites par preparer()
  if (!is.null(attr(Anydata, "journal"))) print(attr(Anydata, "journal"), row.names = FALSE)
  # Valeurs très extrêmes de chaque variable numérique, avec leur numéro de ligne
  for (v in names(Filter(is.numeric, Anydata)))
    # très extrême ?
    if (any(hors(Anydata[[v]]), na.rm = TRUE))
      # n° de ligne du fichier(signalé)
      cat(v, ": hors 3 IQR, lignes", rownames(Anydata)[which(hors(Anydata[[v]]))], "-> erreur de saisie ?\n")
  # Pourcentage de NA par variable (laissés à rpart)
  na <- round(100 * colMeans(is.na(Anydata)), 1)
  if (any(na > 0)) cat("NA (laissés à rpart) :", paste0(names(na)[na > 0], " ", na[na > 0], "%", collapse = ", "), "\n")
  print(attr(Anydata, "rapport"), row.names = FALSE)
  # Effectifs des 2 classes de la cible et classe scorée
  print(table(Anydata[[cible]], dnn = paste("Cible", cible)))
  # classe scorée
  cat("Groupe cible :", attr(Anydata, "groupe_cible"), "\n")
}



### 4. Graphiques selon la cible ----

# boxplots() : une boîte à moustaches par variable numérique, selon la classe de la cible,
# enregistrées dans un fichier PNG (3 graphiques par ligne).
boxplots <- function(Anydata, cible, fichier) {
  cible <- trouver(Anydata, cible)
  # variables numériques
  vars <- names(Filter(is.numeric, Anydata))
  # ouvre le PNG
  png(fichier, 450 * min(3, length(vars)), 400 * ceiling(length(vars) / 3), res = 100)
  # grille 3 colonnes
  par(mfrow = c(ceiling(length(vars) / 3), min(3, length(vars))))
  # 1 boxplot / variable
  for (v in vars) boxplot(Anydata[[v]] ~ Anydata[[cible]], main = v, xlab = cible, ylab = "", col = c("#2a78b5", "#d1495b"))
  # ferme le PNG
  dev.off()
}

# barplots() : un diagramme en barres empilées par variable qualitative
# (effectifs de chaque modalité, colorés selon la classe de la cible), dans un fichier PNG.
barplots <- function(Anydata, cible, fichier) {
  cible <- trouver(Anydata, cible)
  vars <- setdiff(names(Filter(is.factor, Anydata)), cible)
  if (length(vars) == 0) return(invisible(NULL))
  png(fichier, 450 * min(3, length(vars)), 420 * ceiling(length(vars) / 3), res = 100)
  par(mfrow = c(ceiling(length(vars) / 3), min(3, length(vars))), mar = c(7, 4, 3, 1))
  for (v in vars) {
    # Tableau croisé : classes de la cible x modalités de la variable
    tab <- table(Anydata[[cible]], Anydata[[v]])
    barplot(tab, main = v, ylab = "Effectif", las = 2,
            col = c("#2a78b5", "#d1495b"), ylim = c(0, 1.3 * max(colSums(tab))),
            legend.text = TRUE, args.legend = list(x = "topright", title = cible, cex = .8))
  }
  dev.off()
}




## ==== ÉTAPE 2 : Construction de l'arbre et Apprentissage automatique ====

# Entraîner un arbre avec rpart // Choisir sa taille (règle 1-SE)

# methode = 1 : pertinence -> arbre maximal (cp = 0) puis règle 1-SE
# methode = 2 : temps      -> maxdepth = nquest     puis règle 1-SE
# methode = 3 : confiance  -> minbucket = nind      puis règle 1-SE
#
# Règle 1-SE : parmi les sous-arbres, on garde le PLUS PETIT dont l'erreur de validation croisée <= erreur minimale + 1 écart-type.
# Erreur mesurée : erreur équilibrée au seuil pi, avec π = part des positifs ; erreur = (taux de positifs ratés
#   + taux de négatifs mal classés) / 2.

library(rpart)

# --- Nombre de questions max : variables DIFFÉRENTES sur un chemin ---

# nb_questions() : nombre maximum de questions encore à poser à partir d'un nœud.
# Compte les variables différentes sur le chemin le plus long vers une feuille,
# sans les variables déjà connues (une variable n'est jamais reposée).
nb_questions <- function(arbre, noeud = 1, connu = NULL) {
  # Numéros des nœuds (rpart : les enfants du nœud n sont 2n et 2n+1)
  noeuds <- as.integer(rownames(arbre$frame))
  # Variable de coupure de chaque nœud ("<leaf>" pour une feuille)
  var    <- setNames(as.character(arbre$frame$var), noeuds)
  # Feuilles situées sous le nœud de départ
  feuilles <- noeuds[var == "<leaf>" & sapply(noeuds, function(f) noeud %in% (f %/% 2^(0:30)))]
  max(sapply(feuilles, function(f) {
    # Ancêtres de la feuille : n %/% 2, n %/% 4… jusqu'à la racine
    parents <- f %/% 2^seq_len(floor(log2(f)))
    # Variables différentes sur ce chemin, moins celles déjà connues
    length(setdiff(unique(var[as.character(parents[parents >= noeud])]), names(connu)))
  }), 0)
}

# apprentissage() : construit l'arbre de classification puis choisit sa taille
# par validation croisée (règle 1-SE). Renvoie l'arbre final, la classe scorée et le seuil π.
apprentissage <- function(data, varcible, methode = 1, nquest = 5, nind = 10,
                          groupe_cible = attr(data, "groupe_cible"),
                          K = 5, R = 5, seed = 123, graphique = TRUE, courbe = FALSE) {
  ### 1. Contrôles ----
  # La cible peut être donnée par son nom ou son numéro de colonne
  cible <- if (is.numeric(varcible)) names(data)[varcible] else varcible
  if (!cible %in% names(data)) stop("Cible introuvable : ", cible)
  if (!methode %in% 1:3) stop("methode = 1, 2 ou 3")
  y <- factor(data[[cible]])
  if (nlevels(y) != 2) stop("La cible doit être binaire.")
  # Classe scorée (pos) : le groupe cible, sinon la classe minoritaire
  pos <- if (is.null(groupe_cible)) names(which.min(table(y))) else groupe_cible
  
  ### 2. Arbre maximal (cp = 0 : aucune pénalité de complexité, xval : pas de validation croisée), contraint selon la méthode ----
  ctrl <- rpart.control(cp = 0, xval = 0,
                        # profondeur de l'arbre
                        maxdepth  = if (methode == 2) min(nquest, 30) else 30,
                        # nombre minimum d'individus dans chaque feuille
                        minbucket = if (methode == 3) nind else 7,
                        # nombre minimum d'individus dans un nœud pour avoir le droit de le couper
                        minsplit  = if (methode == 3) 2 * nind else 20)
  # ce qu'on predit
  # `` : noms avec espaces acceptés
  formule <- as.formula(paste0("`", cible, "` ~ ."))
  # construit l'arbre de classification
  arbre <- rpart(formule, data = data, method = "class", control = ctrl)
  # si cp=1 : racine de l'arbre
  if (nrow(arbre$cptable) < 2) stop("Aucune coupure possible : pas de questionnaire.")
  
  ### 3. Candidats : un cp par sous-arbre (milieu entre deux lignes de cptable) ----
  # cptable liste les sous-arbres emboîtés ; chaque cp choisi donne un sous-arbre à tester
  cpt <- arbre$cptable[, "CP"]
  # Moyenne géométrique de deux cp voisins : tombe bien entre deux sous-arbres
  cps <- c(1, sqrt(cpt[-1] * cpt[-length(cpt)]))
  cps[length(cps)] <- 0
  
  ### 4. Validation croisée : erreur de chaque sous-arbre sur des individus non vus ----
  # Graine fixe : même découpage à chaque lancement, donc résultats reproductibles
  set.seed(seed)
  # Une ligne par (répétition, pli), une colonne par sous-arbre candidat
  err <- matrix(NA, K * R, length(cps))
  # R répétitions de la validation croisée à K plis
  for (r in 1:R) {
    # Plis stratifiés : chaque pli garde la même proportion des 2 classes
    plis <- integer(length(y))
    for (cl in levels(y)) plis[y == cl] <- sample(rep(1:K, length.out = sum(y == cl)))
    for (k in 1:K) {
      # Apprentissage sur K-1 plis, test sur le pli k
      app  <- data[plis != k, ]
      # Seuil pi calculé sur la partie apprentissage seulement
      pi_k <- mean(app[[cible]] == pos)
      a_k  <- rpart(formule, data = app, method = "class", control = ctrl)
      vrai <- y[plis == k] == pos
      for (j in seq_along(cps)) {
        # Score des individus test avec le sous-arbre j, puis décision au seuil pi
        p   <- predict(rpart::prune(a_k, cp = cps[j]), data[plis == k, ], type = "prob")[, pos]
        dec <- p >= pi_k
        # Erreur équilibrée = (positifs ratés + négatifs mal classés) / 2
        err[(r - 1) * K + k, j] <- (mean(!dec[vrai]) + mean(dec[!vrai])) / 2
      }
    }
  }
  # Tableau des candidats : taille, questions max, erreur moyenne et son écart-type
  tab <- data.frame(cp = cps, feuilles = arbre$cptable[, "nsplit"] + 1,
                    questions = sapply(cps, function(c) nb_questions(rpart::prune(arbre, cp = c))),
                    erreur = colMeans(err), se = apply(err, 2, sd) / sqrt(K))
  
  ### 5. Règle 1-SE ----
  # Borne = erreur minimale + 1 écart-type ; on garde le plus petit arbre sous la borne
  borne <- min(tab$erreur) + tab$se[which.min(tab$erreur)]
  choix <- which(tab$erreur <= borne)[1]
  # racine seule = aucune question
  if (tab$feuilles[choix] == 1) {
    # plus petit arbre avec >= 1 question
    choix <- max(2, which.min(tab$erreur))
    warning("La règle 1-SE garde la racine seule : arbre à ", tab$feuilles[choix], " feuilles retenu.")
  }
  # Élagage de l'arbre maximal à la taille choisie
  final <- rpart::prune(arbre, cp = tab$cp[choix])
  # Seuil pi = part de la classe scorée dans toute la base
  seuil <- mean(y == pos)
  
  ### 6. Graphique : l'arbre (+ courbe 1-SE si courbe = TRUE) ----
  if (graphique) {
    op <- par(mfrow = c(1, 1 + courbe))
    # Courbe erreur / nombre de feuilles, avec la borne 1-SE et l'arbre choisi
    if (courbe) {
      plot(tab$feuilles, tab$erreur, type = "b", pch = 19, log = "x",
           xlab = "Nombre de feuilles", ylab = "Erreur équilibrée (VC)", main = "Règle 1-SE")
      # erreur min + 1 SE
      abline(h = borne, lty = 2)
      points(tab$feuilles[choix], tab$erreur[choix], pch = 4, cex = 2, lwd = 3, col = "brown")
    }
    # Classe affichée dans chaque nœud : décidée au seuil pi (et non à 50 % comme rpart)
    aff <- final
    niv <- attr(aff, "ylevels"); ip <- match(pos, niv)
    p <- aff$frame$yval2[, 1 + length(niv) + ip]
    aff$frame$yval <- aff$frame$yval2[, 1] <- ifelse(p >= seuil, ip, 3 - ip)
    if (requireNamespace("rpart.plot", quietly = TRUE)) {
      # Étiquette de chaque nœud : classe, probabilités à 2 décimales, % des individus
      etiquette <- function(x, labs, digits, varlen)
        paste0(niv[x$frame$yval], "\n",
               apply(x$frame$yval2[, 1 + length(niv) + seq_along(niv), drop = FALSE], 1,
                     function(r) paste(sprintf("%.2f %%", 100 * r), collapse = "  ")),
               "\n", round(100 * x$frame$n / x$frame$n[1]), "%")
      rpart.plot::rpart.plot(aff, extra = 104, roundint = FALSE, node.fun = etiquette)
    } else { plot(aff, uniform = TRUE, margin = .1); text(aff, use.n = TRUE, pretty = 0, cex = .8) }
    title(sprintf("Méthode %d : %d feuilles, %d questions max", methode, tab$feuilles[choix], tab$questions[choix]))
    par(op)
  }
  # Résultat : arbre final, cible, classe scorée, seuil pi, tableau des candidats, arbre choisi
  list(arbre = final, cible = cible, positive = pos, seuil = seuil,
       table = tab, choix = tab[choix, ])
}


## ==== ÉTAPE 3 : Transformation de l'arbre en questionnaire ====


# À chaque nœud : variable de coupure -> question adaptée au type ->
# réponse validée -> branche exacte de rpart. Une variable déjà connue n'est jamais reposée. Arrêt : feuille ou arrêt anticipé.
# Sortie : classe (seuil pi), score, probabilités, effectifs, fiabilité.

### --- Texte -> valeur valide (NA si invalide) ------------------------------
# convertir() : transforme une réponse tapée en valeur utilisable par l'arbre.
# Qualitative : numéro de la liste ou nom de la modalité ; numérique : nombre (virgule acceptée).
convertir <- function(rep, x) {
  rep <- trimws(as.character(rep))
  if (is.factor(x)) {
    # Réponse = numéro de la modalité dans la liste
    k <- suppressWarnings(as.integer(rep))
    if (!is.na(k) && k >= 1 && k <= nlevels(x)) return(levels(x)[k])
    # Réponse = nom de la modalité (majuscules et accents ignorés grâce à cle())
    return(levels(x)[match(cle(rep), cle(levels(x)))])
  }
  val <- suppressWarnings(as.numeric(sub(",", ".", rep)))
  if (is.finite(val)) val else NA
}

### --- Question adaptée au type, reposée si la réponse est invalide ---------
# poser_question() : pose la question d'une variable (liste numérotée ou nombre à taper),
# vérifie la réponse et la redemande si elle est invalide (5 essais maximum).
poser_question <- function(v, x, lire = readline, essais = 5) {
  for (e in 1:essais) {
    # Qualitative : affiche la liste des modalités numérotées
    if (is.factor(x)) {
      cat("Question : ", v, " ? (0 = je ne sais pas)\n\n",
          paste0(seq_along(levels(x)), ": ", levels(x), "\n"), "\n", sep = "")
      rep <- paste(lire("Selection: "))
      # Numérique : demande un nombre
    } else rep <- paste(lire(paste0("Question : ", v, " ? (? = je ne sais pas) ")))
    # "Je ne sais pas" : réponse inconnue (NA), l'arbre utilisera un substitut
    if (trimws(rep) %in% c("?", "") || (is.factor(x) && trimws(rep) == "0")) return(NA)
    val <- convertir(rep, x)
    if (is.na(val)) { cat("Réponse invalide, recommencez.\n"); next }
    if (is.numeric(x)) {
      # Variable entière (âge, nombre d'enfants…) : un nombre décimal est refusé
      if (all(x == round(x), na.rm = TRUE) && val != round(val)) { cat("Un nombre entier est attendu.\n"); next }
      # Valeur hors du minimum-maximum observé : on demande confirmation
      if ((val < min(x, na.rm = TRUE) || val > max(x, na.rm = TRUE)) &&
          tolower(lire(paste(val, "est hors de l'observé. Confirmer ? (o/n) : "))) != "o") next
    }
    return(val)
  }
  cat("Trop d'essais : réponse notée inconnue.\n"); NA
}

### --- Branche à suivre selon une ligne de arbre$splits ---------------------
# direction() : indique la branche (gauche ou droite) à suivre selon la réponse,
# en appliquant exactement la règle de coupure de rpart.
direction <- function(arbre, l, val) {
  if (is.na(val)) return(NA)
  s <- arbre$splits[l, ]
  # Coupure numérique : ncat = -1 -> gauche si valeur < seuil ; ncat = 1 -> gauche si valeur >= seuil
  if (s["ncat"] == -1) return(if (val <  s["index"]) "gauche" else "droite")
  if (s["ncat"] ==  1) return(if (val >= s["index"]) "gauche" else "droite")
  # Coupure qualitative : la table csplit dit pour chaque modalité 1 = gauche, 3 = droite
  code <- arbre$csplit[s["index"], match(val, attr(arbre, "xlevels")[[rownames(arbre$splits)[l]]])]
  c("gauche", NA, "droite")[code]
}

### --- Fiabilité du classement : pi et intervalle de Wilson + règle Eurostat (EU-SILC) ---
#   faible  : n < 20 (Eurostat : non publié) ou pi dans l'intervalle à 95 % (on ne peut pas trancher)
#   moyenne : 20 <= n < 50 (Eurostat : drapeau « u ») ou pi dans l'intervalle à 99 %
#   élevée  : n >= 50 et pi hors de l'intervalle à 99 %

# num_fr() : écrit un nombre à la française (12.3 -> "12,3")
num_fr <- function(x, d = 2) formatC(as.numeric(x), format = "f", digits = d, decimal.mark = ",")

# wilson() : intervalle de confiance de Wilson du score p, calculé sur n individus (95 % par défaut)
wilson <- function(n, p, z = 1.96) {
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  marge  <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(bas = max(0, centre - marge), haut = min(1, centre + marge), marge = marge)
}

# fiabilite() : niveau selon l'effectif n, le score p et le seuil pi
fiabilite <- function(n, p, seuil) {
  # pi est-il dans l'intervalle de Wilson ? (95 % : z = 1,96 ; 99 % : z = 2,576)
  dedans <- function(z) { ic <- wilson(n, p, z); ic["bas"] <= seuil && seuil <= ic["haut"] }
  if (n < 20 || dedans(1.96)) "faible"
  else if (n < 50 || dedans(2.576)) "moyenne"
  else "elevee"
}

### --- Arbre avec le chemin emprunté (classes affichées au seuil pi) ---------
# tracer_chemin() : dessine l'arbre et surligne en bleu le chemin suivi par l'individu.
tracer_chemin <- function(res, visites) {
  # Classe de chaque nœud décidée au seuil pi (comme dans apprentissage())
  aff <- res$arbre; niv <- attr(aff, "ylevels"); ip <- match(res$positive, niv)
  p <- aff$frame$yval2[, 1 + length(niv) + ip]
  aff$frame$yval <- aff$frame$yval2[, 1] <- ifelse(p >= res$seuil, ip, 3 - ip)
  # Dessin de l'arbre ; plot() renvoie les coordonnées des nœuds
  xy <- plot(aff, uniform = TRUE, margin = 0.1, main = "Chemin emprunte")
  text(aff, use.n = TRUE, pretty = 0, cex = 0.8)
  # Chemin : traits bleus entre les nœuds visités, puis cercle sur le nœud d'arrêt
  k <- match(visites, as.integer(rownames(aff$frame)))
  for (j in seq_along(k)[-1])
    lines(xy$x[k[c(j - 1, j, j)]], xy$y[k[c(j - 1, j - 1, j)]], col = "blue", lwd = 3)
  points(xy$x[tail(k, 1)], xy$y[tail(k, 1)], pch = 1, cex = 3, lwd = 2, col = "blue")
}

## ==== ÉTAPE 4 : Parcours de l'arbre = questionnaire ====

# parcourir_arbre() : le questionnaire. Part de la racine, pose la question du nœud
# (sauf si la réponse est déjà connue), suit la branche, et s'arrête sur une feuille
# ou un arrêt anticipé. Affiche classe, score, effectifs et fiabilité.
parcourir_arbre <- function(res, data, indiv = NULL, max_questions = Inf,
                            purete = 1.01, nmin = 0, graphique = FALSE, lire = readline) {
  ### 1. Lecture de l'arbre ----
  # Colonnes texte -> facteurs, pour afficher des listes de choix
  data[] <- lapply(data, function(x) if (is.character(x) || is.logical(x)) factor(x) else x)
  # frame = un nœud par ligne (variable, effectif, probabilités) ; ids = numéros des nœuds
  arbre <- res$arbre; fr <- arbre$frame; ids <- as.integer(rownames(fr))
  niv <- attr(arbre, "ylevels")
  # Position de la coupure principale de chaque nœud dans la table arbre$splits
  ligne <- cumsum(c(1, fr$ncompete + fr$nsurrogate + (fr$var != "<leaf>")))
  
  ### 2. Réponses connues à l'avance (règles de l'étape 1 ; invalides -> question) ----
  # connu = réponses déjà disponibles (elles ne seront pas reposées)
  connu <- list()
  if (!is.null(indiv)) {
    indiv <- as.data.frame(indiv)
    if (nrow(indiv) != 1) stop("'indiv' doit avoir une seule ligne.")
    # nom mal écrit -> prévenir
    inconnues <- setdiff(names(indiv), names(data))
    if (length(inconnues)) warning("Variables inconnues ignorées : ", paste(inconnues, collapse = ", "))
    # Mêmes règles de nettoyage que la base d'apprentissage
    regles <- attr(data, "regles")
    if (!is.null(regles)) indiv <- appliquer_regles(as.data.frame(lapply(as.list(indiv), as.character)), regles)
    # On garde seulement les réponses valides
    for (v in intersect(names(indiv), setdiff(names(data), res$cible))) {
      val <- convertir(indiv[[v]], data[[v]])
      if (!is.na(val)) connu[[v]] <- val
    }
  }
  
  ### 3. Parcours nœud par nœud ----
  # Départ à la racine (nœud 1), aucune question posée
  noeud <- 1; nq <- 0; arret <- "feuille"; visites <- 1
  repeat {
    # Probabilités des classes dans le nœud courant
    i <- match(noeud, ids); p <- fr$yval2[i, 1 + length(niv) + seq_along(niv)]
    # Arrêts : feuille atteinte, ou nœud assez pur (option purete)
    if (fr$var[i] == "<leaf>") break
    if (max(p) >= purete) { arret <- "purete atteinte"; break }
    v <- as.character(fr$var[i]); origine <- "deja connue"
    # Réponse inconnue : on pose la question (si le maximum de questions n'est pas atteint)
    if (is.null(connu[[v]])) {
      if (nq >= max_questions) { arret <- "max de questions"; break }
      cat(sprintf("\n[Question %d sur %d au maximum]\n", nq + 1,
                  nq + min(nb_questions(arbre, noeud, connu), max_questions - nq)))
      connu[[v]] <- poser_question(v, data[[v]], lire); nq <- nq + 1; origine <- "question"
    }
    # Branche à suivre selon la réponse
    sens <- direction(arbre, ligne[i], connu[[v]])
    # Réponse inconnue : on essaie les variables de substitution de rpart, dans l'ordre
    for (l in ligne[i] + fr$ncompete[i] + seq_len(fr$nsurrogate[i])) {
      if (!is.na(sens)) break
      vs <- rownames(arbre$splits)[l]
      if (!is.null(connu[[vs]])) sens <- direction(arbre, l, connu[[vs]])
      if (!is.na(sens)) origine <- paste("inconnue -> substitut", vs)
    }
    # sinon : branche majoritaire
    if (is.na(sens)) {
      sens <- if (2 * fr$n[match(2 * noeud, ids)] >= fr$n[i]) "gauche" else "droite"
      origine <- "inconnue -> branche majoritaire"
    }
    # Nœud suivant : 2n à gauche, 2n+1 à droite (numérotation rpart)
    suivant <- 2 * noeud + (sens == "droite")
    # Arrêt anticipé si le nœud suivant a trop peu d'individus (option nmin)
    if (fr$n[match(suivant, ids)] < nmin) { arret <- "effectif minimum"; break }
    # Règle activée affichée : nœud, variable, réponse, seuil, branche, origine de la réponse
    s <- arbre$splits[ligne[i], ]
    cat(sprintf("Noeud %d : %s = %s%s -> %s (%s)\n", noeud, v, format(connu[[v]]),
                if (abs(s["ncat"]) == 1) paste(" ; seuil =", s["index"]) else "", sens, origine))
    noeud <- suivant; visites <- c(visites, noeud)
  }
  
  ### 4. Sorties : classe, score, effectifs, fiabilité ----
  # Score = part de la classe scorée dans le nœud d'arrêt
  score  <- p[match(res$positive, niv)]
  # Classe prédite : classe scorée si score >= pi, sinon l'autre classe
  classe <- if (score >= res$seuil) res$positive else setdiff(niv, res$positive)
  # Effectifs de chaque classe dans le nœud d'arrêt
  eff    <- fr$yval2[i, 1 + seq_along(niv)]
  # Intervalle de Wilson à 95 % du score
  ic     <- wilson(fr$n[i], score)
  cat(sprintf("\n--- RESULTATS ---\nPrediction : %s | Score de '%s' : %.2f %% | Questions : %d | Arret : %s\nProbabilites : %s\nEffectifs : %d sur %d\nFiabilite : %s\nIntervalle de Wilson 95 %% : [%s ; %s] %%\n",
              classe, res$positive, 100 * score, nq, arret,
              paste0(niv, " = ", round(100 * p, 1), " %", collapse = " ; "),
              eff[match(classe, niv)], fr$n[i], fiabilite(fr$n[i], score, res$seuil),
              num_fr(100 * ic["bas"]), num_fr(100 * ic["haut"])))
  
  ### 5. Graphique : arbre + chemin emprunté ----
  if (graphique) tracer_chemin(res, visites)
  # Résultat renvoyé sans affichage (utilisable par Shiny ou par un autre programme)
  invisible(list(classe = classe, score = unname(score), probabilites = setNames(p, niv),
                 effectifs = setNames(eff, niv), questions = nq, arret = arret, chemin = visites, reponses = connu))
}


# ==== ÉTAPE 5 : Questionnaire ====

#  data = base d'apprentissage ; indiv = réponses déjà connues (ou NULL)
#  methode = 1 pertinence, 2 temps (nquest), 3 confiance (nind)
#  seuil = pureté en % pour l'arrêt anticipé (100 = désactivé)
#  count = effectif minimum d'un nœud pour continuer (0 = désactivé)

# Questionnaire() : tout en un seul appel. Construit l'arbre (étape 2)
# puis pose les questions et donne la prédiction (étape 4).
Questionnaire <- function(data, indiv = NULL, methode = 1, nquest = 5, nind = 10,
                          varcible, seuil = 100, count = 0, groupe_cible = NULL,
                          graphique = TRUE, seed = 123, lire = readline) {
  ## 1. Apprentissage ----
  if (is.null(groupe_cible)) groupe_cible <- attr(data, "groupe_cible")
  res <- apprentissage(data, varcible, methode = methode, nquest = nquest, nind = nind,
                       groupe_cible = groupe_cible, seed = seed, graphique = FALSE)
  
  ## 2. Questionnaire + prédiction ----
  # seuil en % converti en proportion (100 % = pas d'arrêt par pureté)
  parcourir_arbre(res, data, indiv = indiv, purete = if (seuil >= 100) 1.01 else seuil / 100,
                  # graphique : arbre + chemin
                  nmin = count, graphique = graphique, lire = lire)
}




# ==== Lancement du Questionnaire ====

## 1. Paramètres ----
# Fenêtre de choix du fichier de données
fichier <- file.choose()

## 2. Importation, choix de la cible et préparation (étape 1) ----
Anydata <- importer(fichier)
# 1re question : choisir la variable cible parmi les colonnes (redemandée si 0)
repeat {
  k <- menu(names(Anydata), title = "Question : quelle est la variable cible (à prédire) ?")
  # ? = pas de choix : on redemande
  if (k > 0) break
  cat("Choisis un numéro de colonne.\n")
}
# nom de la colonne choisie
cible   <- names(Anydata)[k]
# Nettoyage de la base (étape 1)
Anydata <- preparer(Anydata, cible = cible)
# nom exact de la cible
cible   <- trouver(Anydata, cible)

# Journal des transformations enregistré dans un fichier CSV
write.csv(attr(Anydata, "journal"), "journal_preparation.csv", row.names = FALSE)

## 3. Apprentissage et visualisation de l'arbre (étape 2) ----
# 1 pertinence, 2 temps, 3 confiance
res <- apprentissage(Anydata, cible, methode = 1)


## 4.  Test   ----
# Individu incomplet
indiv <- file.choose()
# Questionnaire pour prédit la classe de l'individu
sortie <- parcourir_arbre(res, Anydata, indiv = indiv)




 

