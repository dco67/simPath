# simPath — L'analyse des chemins

**simPath** est une application Shiny pédagogique, en français, pour apprendre l'analyse des chemins (*path analysis*) sur variables observées.

- **Application en ligne :** <https://shiny.dcstats.org/simPath/>
- **Manuel :** <https://dcstats.org/simPath/>

## En bref

L'étudiant construit son modèle directement dans le diagramme, sans écrire de code : un clic sur une variable, puis sur une autre, ajoute une flèche. Le modèle est aussitôt réestimé (lavaan, maximum de vraisemblance) :

- coefficients non standardisés et standardisés, R², termes d'erreur (1 − R²);
- ajustement global (χ², CFI, RMSEA, SRMR) avec un verdict commenté;
- résidus de corrélation bruts et standardisés, indices de modification;
- décomposition d'une corrélation selon la règle de traçage de Wright.

Les données des scénarios sont **simulées à partir d'un modèle connu**. On peut donc calculer les effets indirects par bootstrap, comparer des modèles emboîtés ou équivalents, refaire l'étude des centaines de fois, puis confronter son modèle à « la vérité ».

## Contenu

- **Cinq scénarios simulés** : réussite scolaire, cause commune (glaces et noyades), programme de formation, stress au travail, sommeil et humeur.
- **Deux études publiées** (Schumacker et Lomax; Keith) : les données reproduisent exactement la matrice du livre, on retrouve donc ses résultats.
- **Missions guidées** dans chaque scénario, chacune menant à une idée clé.
- **Mode avancé** : corrélations entre termes d'erreur, modèles partiellement récursifs et *bow patterns* (terminologie de Kline).
- **Variables non mesurées** : décocher une variable simule une étude qui l'aurait omise.
- **Onglets** Effets indirects, Comparer, Répliquer l'étude, La vérité et Rapport (téléchargeable en HTML).

## Exécuter l'application localement

```r
install.packages(c("shiny", "bslib", "lavaan", "ggplot2", "DT", "MASS"))
shiny::runApp("simPath")
```

Le dossier contient `app.R` (interface et serveur) et `global.R` (moteur : scénarios, simulation, estimation, missions).

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
