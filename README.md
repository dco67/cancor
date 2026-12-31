# Analyse canonique des corrélations

**Simuler et interpréter une analyse canonique des corrélations.**

Cette application Shiny, entièrement en français, fait partie de [DCStats](https://dcstats.org), un ensemble gratuit d'applications et de manuels pour apprendre les statistiques.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/cancor/)
- [Consulter le manuel pédagogique](https://dcstats.org/cancor)

## Dans l'application

- Introduction
- Démarrage
- Concepts
- L'idée de base
- De r à Rc
- Variables canoniques
- Dimensions multiples
- Théorie
- Cas particuliers
- Séquence analytique
- Données
- Tableau RxC
- Analyse
- Comparaison

## Exécuter l'application localement

Installez R, puis les paquets nécessaires :

```r
install.packages(c("shiny", "bslib", "ggplot2", "DT", "MASS", "CCA", "CCP", "heplots", "dplyr", "tidyr", "rhandsontable", "shinyjs", "knitr", "ca", "reshape2", "haven", "scales", "rmarkdown"))
```

Depuis le dossier du dépôt :

```r
shiny::runApp()
```

## Licence

Code de l'application : GPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l'adapter et le distribuer à des fins non commerciales, en citant l'auteur et en partageant vos adaptations sous la même licence.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
