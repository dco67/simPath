# simPath — Comprendre et pratiquer l'analyse des chemins

**Édition 2.0.0 — 27 novembre 2026**  
Daniel Coulombe, Ph. D. — <https://dcstats.org>

simPath est une application Shiny pédagogique en français, accompagnée d'un manuel Quarto et d'un projet de recherche guidé. Elle s'adresse à des étudiants qui connaissent déjà la régression multiple. Elle permet de construire, estimer, critiquer et documenter un modèle de chemins sur variables observées continues.

## Ce que contient cette édition

- L'application : scénarios simulés, estimation ML ou MLR, effets directs/indirects/totaux, modèles comparés, réplications et données personnelles au format CSV.
- Le manuel : progression conceptuelle, exercices corrigés, six expériences de compréhension et trois modules consacrés à la préparation, à l'analyse et à la rédaction d'une recherche.
- Un projet intégrateur : deux échantillons synthétiques indépendants, consignes et dictionnaire pour les étudiants; générateur et corrigé dans un dossier enseignant distinct.
- Des tests exécutables et un bilan de validation dans `revision/`.

Les coefficients **b** sont exprimés dans les unités originales. Les coefficients **β** et les effets standardisés utilisent la convention `std.all` de lavaan, fondée sur les variances impliquées par le modèle. Le diagramme et les tableaux emploient la même convention. Les modèles ne sont déclarés emboîtés ou équivalents que lorsque les relations entre leurs contraintes sont établies dans le périmètre pris en charge.

## Démarrer l'application

Installer les dépendances une fois, dans R :

~~~r
install.packages(c("shiny", "bslib", "lavaan", "ggplot2", "DT", "MASS",
                   "jsonlite", "digest", "zip"))
~~~

Puis, depuis le dossier qui contient `simPath` :

~~~r
shiny::runApp("simPath")
~~~

Si le répertoire courant est déjà `simPath`, utiliser `shiny::runApp(".")`. **Les trois fichiers `app.R`, `global.R` et `recherche.R` doivent rester ensemble.** Le lancement n'installe aucun paquet automatiquement.

Pour un serveur Shiny, transférer ces trois fichiers et les éventuelles ressources du dossier d'application dans le répertoire de l'application, puis vérifier les dépendances du compte qui exécute Shiny. Les adresses historiques sont <https://shiny.dcstats.org/simPath/> et <https://dcstats.org/simPath/>; cette archive ne met pas ces sites à jour automatiquement.

## Données, estimation et traçabilité

Dans les scénarios, **Appliquer N et graine** applique les paramètres saisis et la graine indiquée. **Tirer un nouvel échantillon** applique une nouvelle graine affichée et réutilisable. La provenance affichée décrit les données effectivement analysées. Modifier le modèle, les données ou les options invalide les résultats auxiliaires devenus périmés.

L'import CSV accepte 2 à 12 variables numériques et au moins 4 observations. Ces bornes sont des contraintes de l'interface, **pas une justification de la taille d'échantillon d'une recherche**. Les noms sont normalisés si nécessaire; la correspondance est conservée. Les valeurs manquantes sont signalées. Les lignes en double sont signalées et conservées. Les variables constantes, les valeurs infinies et les colonnes non numériques sont refusées.

Choisir explicitement la suppression des cas incomplets ou FIML et l'estimateur ML ou MLR. L'estimation utilise un modèle conjoint avec `fixed.x = FALSE`, `meanstructure = TRUE` et `auto.cov.y = FALSE`. Les hypothèses de traitement des données manquantes et les limites de l'interprétation causale restent à justifier dans le protocole.

Les scénarios inspirés de publications utilisent des données **synthétiques construites à partir de moments de référence**. Il ne s'agit pas des observations originales des auteurs. Les réplications du simulateur portent sur un mécanisme générateur connu; elles ne constituent pas une estimation automatique de la puissance d'une étude réelle importée.

## Sauvegarder et reprendre une analyse

L'onglet Rapport permet d'exporter un dossier ZIP qui conserve les données numériques, le modèle, les options, les décisions, les résultats courants, les graines pertinentes, les versions et le moteur R utilisé. Après extraction :

~~~sh
Rscript rejouer.R
~~~

Le script réestime le modèle, compare les coefficients aux valeurs archivées et refait le bootstrap lorsqu'il est présent. Les réplications sont également refaites lorsque leur générateur et leurs réglages ont été archivés. La reprise d'un projet dans l'application restaure les données, le modèle, les options et les décisions; les résultats sont recalculés. L'import n'exécute aucun code contenu dans le ZIP.

## Manuel et matériel de cours

- Pour lire le livre : ouvrir `Manuel/_book/Manuel_simPath.pdf` ou `Manuel/_book/index.html`.
- Pour commencer le projet : ouvrir `materiel_recherche/etudiant/DEMARRER.html`.
- Pour préparer le cours et la correction : ouvrir `materiel_recherche/enseignant/CAHIER_ENSEIGNANT.html`.

Les fichiers sont organisés ainsi :

- `Manuel/` : sources Quarto et livre reconstruit dans `_book/`.
- `materiel_recherche/` : activités, projet étudiant et matériel enseignant.
- `tests/` : contrôles du moteur, du serveur Shiny et de la reproductibilité.
- `revision/` : journal des corrections, validation et script de contrôle global.

Pour reconstruire le manuel, installer Quarto et les dépendances R documentaires :

~~~r
install.packages(c("knitr", "rmarkdown", "yaml"))
~~~

Puis, depuis le dossier de l'application :

~~~sh
quarto render Manuel
~~~

La sortie PDF nécessite une installation LaTeX fonctionnelle. Le manuel embarque une copie du moteur; le contrôle de livraison vérifie qu'elle correspond à celle de l'application.

## Vérifier la livraison

~~~sh
Rscript revision/valider-simpath.R
Rscript revision/valider-simpath.R --complet
~~~

La première commande lance les tests R et conserve les journaux. La seconde reconstruit également le manuel. Dans PowerShell, si Rscript n'est pas dans le PATH, utiliser le chemin de votre installation, par exemple :

~~~powershell
$Rscript = "C:\Program Files\R\R-4.6.0\bin\Rscript.exe"
& $Rscript revision/valider-simpath.R
~~~

Le bilan `revision/VALIDATION.md` précise l'environnement réellement utilisé, les vérifications effectuées et celles qui restent à réaliser, notamment la recette Windows et l'essai pédagogique avec des étudiants.

## Licence

Code de l’application : GPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `Manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l’adapter et le distribuer à des fins non commerciales, en citant l’auteur et en partageant vos adaptations sous la même licence.
