# SMART-SCORE

**Système intelligent de scoring par questionnaire dynamique et personnalisé**
Projet Master 2 SSD MIND/SIAD · Montpellier · Décembre 2026

SMART-SCORE transforme un **arbre de classification** (CART, package `rpart`) en **questionnaire adaptatif** : une question à la fois, la suivante dépend de la réponse, et l'outil s'arrête dès qu'il peut donner un **score**, une **classe** et un niveau de **fiabilité**.

Le code est **générique** : il fonctionne sur toute base dont la variable cible a **2 classes** (crédit, churn, médical, marketing…).

> 📄 La méthode complète, les justifications et les résultats sont dans **`Smart_Score/Documentation/SMART-SCORE_Kevin YONKEU.pdf`**.

---

## L'essentiel

```mermaid
flowchart LR
    A[1. Données<br/>importer + préparer] --> B[2. Arbre CART<br/>validation croisée + règle 1-SE]
    B --> C[3. Arbre → questions]
    C --> D[4. Questionnaire<br/>adaptatif]
    D --> E[Score, classe, fiabilité]
    D -.-> F[5. Application Shiny]
```

- **Préparation automatique** : tous formats (CSV, Excel, SPSS, Stata, SAS, JSON), écritures harmonisées, modalités rares regroupées ; chaque transformation est notée dans `journal_preparation.csv`.
- **3 stratégies d'arbre** : *pertinence* (meilleure prédiction), *temps* (nombre max de questions), *confiance* (nombre min d'individus par feuille).
- **Seuil π** = part du groupe cible dans la base : un individu est classé dans ce groupe si son score dépasse cette moyenne.
- **Fiabilité** du score jugée par l'**intervalle de Wilson** à 95 % et l'effectif de la feuille.
- **Exemple (base crédit, 500 clients)** : 2 à 4 questions suffisent ; les premières portent sur les incidents de paiement et le taux d'endettement.

---

## Application Shiny

![Interface Shiny de SMART-SCORE](images/interface_shiny.png)

*À gauche : fichier, cible, groupe cible et méthode. Au centre : les questions et le résultat (score, fiabilité, intervalle de Wilson). À droite : l'arbre et le chemin suivi par l'individu.*

---

## Contenu du dépôt

| Fichier | Rôle |
|---|---|
| `Smart_Score/Scripts/Scoring Smart Complet.R` | Code complet : fonctions, questionnaire en console, application Shiny. |
| `Smart_Score/Scripts/Questionnaire adaptatif.R` | Questionnaire en console seul. |
| `Smart_Score/Scripts/Shiny.R` | Interface web. |
| `Smart_Score/Scripts/Packages.R` | Packages nécessaires au projet. |
| `Smart_Score/boxplots.png`, `journal_preparation.csv` | Exemples de sorties. |
| `images/interface_shiny.png` | Capture de l'application. |
| `Smart_Score/Documentation/SMART-SCORE_Kevin YONKEU.pdf` | Documentation complète. |

---

## Marche à suivre pour lancer le projet

### 1. Prérequis
**R ≥ 4.0** ([cran.r-project.org](https://cran.r-project.org)) ; **RStudio** conseillé.

### 2. Installer les packages (une seule fois)

```r
install.packages("rpart")
install.packages("rpart.plot")
install.packages("readxl")
install.packages("haven")
install.packages("jsonlite")
install.packages("shiny")
```

### 3. Charger les packages (à chaque session)

```r
library(rpart)
library(rpart.plot)
library(readxl)
library(haven)
library(jsonlite)
library(shiny)
```

### 4. Lancer le questionnaire

**Dans la console R :**

```r
source(file.choose(), echo = TRUE)
```

**Dans RStudio :** ouvrir le script puis cliquer sur **Source** (ou Ctrl + Maj + S, Cmd + Maj + S sur Mac).

Ensuite :
1. choisir le script (`Scoring Smart Complet.R` ou `Questionnaire adaptatif.R`) ;
2. choisir le fichier de données ;
3. taper le **numéro de la variable cible** puis Entrée ;
4. répondre aux questions dans la console : le score, la classe et l'arbre s'affichent à la fin.

> ⚠️ **Ne pas copier-coller tout le script dans la console** : le menu de choix de la cible lirait les lignes suivantes comme des réponses. Toujours utiliser `source()` ou le bouton **Source**.

### 5. Lancer l'application Shiny
Sourcer `Scoring Smart Complet.R` (il se termine par l'application), ou, si les fonctions sont déjà chargées :

```r
source("Shiny.R")
```

### 6. Problèmes fréquents

| Message | Solution |
|---|---|
| `there is no package called '...'` | Refaire l'étape 2. |
| `could not find function "importer"` | Le script n'a pas été sourcé : refaire l'étape 4. |
| `cannot open the connection` | Le fichier n'est pas dans le dossier de travail : utiliser `source(file.choose(), echo = TRUE)`. |
| `La cible doit être binaire.` | Choisir une variable à 2 classes. |
