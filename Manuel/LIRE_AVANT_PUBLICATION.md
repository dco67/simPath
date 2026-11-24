# Manuel simPath — édition du 24 novembre 2026

## Contenu

Préface, mode d’emploi (première analyse guidée du scénario Réussite scolaire),
dix chapitres, trente exercices et leurs corrigés, cinq annexes (notation et
aide-mémoire, solutionnaire, scénarios, dépannage, glossaire), bibliographie.

Chaque chapitre comprend : un lien vers l’application à l’endroit utile,
objectifs, idée centrale, encadrés « Dans l’application » avec captures, un
atelier guidé dont l’activité de transfert a une réponse repliée, « À retenir »,
un quiz replié et trois exercices.

Terminologie : celle de Kline (2023) — récursif, partiellement récursif,
non récursif (boucle ou *bow pattern*).

## Les nombres sont calculés

Tous les nombres et toutes les figures R sont calculés à la compilation avec le
moteur de l’application (copie conforme de `global.R` dans `moteur/`), par
`_common.R`, sur les données par défaut (N = 400, graine 2026). Aucun résultat
n’est recopié à la main. Les analyses de référence (dont les réplications et le
bootstrap) sont mises en cache dans `_reference.rds`; le cache est recalculé
automatiquement si `moteur/global.R`, la version de lavaan ou `REF_VERSION`
(dans `_common.R`) change. Compter environ une minute.

Si vous modifiez `global.R` de l’application, recopiez-le dans `moteur/`.

## Recompiler

Il faut R avec les paquets de l’application (lavaan, MASS, ggplot2) plus knitr,
rmarkdown et ragg, en plus de Quarto et de TinyTeX :

```bash
quarto render --to html
quarto render --to pdf
```

`freeze: auto` conserve les calculs des chapitres dans `_freeze/`. Après une
modification de `_common.R` ou du moteur, supprimer `_freeze/` (et au besoin
`_reference.rds`) avant de recompiler.

## Captures et liens

- Captures de l’application : `images/app/`; figure des types de modèles :
  `images/fig-types.png`; couverture : `cover.svg` → `cover.png`.
- Les liens « Du manuel à l’application » utilisent des paramètres d’adresse
  (`?onglet=construire&scen=plage&avance=1`) que l’application révisée
  reconnaît : publier le nouvel `app.R` en même temps que le manuel.
- Le manuel HTML est prévu pour https://dcstats.org/simPath/ et l’application
  pour https://shiny.dcstats.org/simPath/.
