# Données compatibles avec Smart Score

Les données ne sont pas incluses dans ce dépôt. Téléchargez un jeu de données ci-dessous, puis placez le fichier `.csv` dans ce dossier `Data/`.

## Jeux de données compatibles
- [Prédiction du risque des maladies thyroïdiennes](https://www.kaggle.com/datasets/badriabouchelaghem/prdiction-du-risque-des-maladies-thyrodiennes)
- [Crédit bancaire normalisé](https://www.kaggle.com/datasets/jacksongourdet/credit-bancaire-normalise-csv-6-94-kb)

## Fichier test (individus)
Pour chaque jeu de données, il faut un fichier test (individus) contenant un individu avec des informations incomplètes, avec les mêmes variables que le jeu de données d'origine.
Ce fichier sert à :
- **le questionnaire** : il pose les questions correspondant aux informations manquantes ;
- **la prédiction** : une fois les informations complétées, le modèle prédit le résultat pour cet individu.
