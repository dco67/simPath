# simPath 2.1.0 — Journal de révision

**2 décembre 2026** — Révision de l'interface et de la robustesse, avec mise à jour du manuel.

## Corrections

- **Données importées à échelles très différentes.** Au-delà d'un rapport de 1 000 entre variances, lavaan peut ne plus calculer les erreurs-types (le défaut de Glaces et noyades, corrigé le 27 novembre, venait de là). simPath le détecte à l'import, propose de diviser les plus grandes variables par une puissance de 10 (bouton *Changer ces unités*, modèle conservé, décision consignée au journal) et remplace le message d'échec par une explication et un remède (`diagnostic_echelles()`, `message_echelles()`).
- **Précision des coefficients b.** Décimales choisies ligne par ligne selon l'erreur-type (`dec_se()`, `frd()`) : 0,013 (0,003) au lieu de 0,01 (0,00). Diagramme en b, tableau des coefficients et rapport.
- **Résidus standardisés** à deux décimales : 1,957 n'apparaît plus « 2,0 » alors qu'il ne dépasse pas 1,96.
- **Comparer** : test de différence au format français (« Δχ² = 40,52, p < 0,001 »), ligne en double supprimée.
- **Effets indirects** : « — » au lieu d'un IC « [0,000 ; 0,000] » pour les paires sans chemin indirect.
- **Répliquer l'étude** : vue simple en β (comme les histogrammes), détails techniques sur demande; virgule décimale sur les axes; méthode des indirects écrite une seule fois.
- **Typographie** : plus d'espace parasite autour du gras et de l'italique (`strong()`/`em()` avec `.noWS = "outside"`).

## Lisibilité

- Panneau latéral collant, qui défile indépendamment de la page (écrans d'au moins 768 px) : le diagramme reste visible pendant qu'on change un réglage. Barre de navigation collante.
- Textes du diagramme agrandis (R², termes d'erreur, r, covariances).
- Coefficients en pleine largeur sous l'ajustement global.
- Comparer : diagrammes lisibles, l'un sous l'autre; flèches propres à un seul modèle en violet épais; méthode repliée sous *Détails de la méthode*.

## Pédagogie

- Effets direct, indirect et total affichés dès qu'un modèle est estimé (`effets_ponctuels()`); le bouton devient *Calculer les intervalles (bootstrap)*. Les paires avec chemin indirect viennent en tête (`ordonner_effets()`), et le rapport reprend ces effets en attendant le bootstrap.

## Tests et manuel

- `tests/test-statistics.R` : 17 groupes (trois nouveaux : chaque scénario s'estime sans avertissement à N = 60 et 400; diagnostic et remède des échelles; décimales et effets ponctuels identiques au bootstrap). Correction d'un test qui écrasait la fonction `fr()`.
- Manuel : 24 captures refaites et une nouvelle (`ch12_echelles.png`); textes ajustés (parcours, ch. 5, 6, 8, 12, annexe D); `REF_VERSION` 3.1; `valider-manuel.R` vérifie désormais que chaque capture citée existe au lieu d'interdire les captures.

# simPath 2.0.0 — Journal de révision

**27 novembre 2026** — Révision coordonnée de l'application, du manuel et du matériel de transfert à la recherche.

## But pédagogique

Amener un étudiant qui connaît la régression multiple à comprendre ce qu'un système d'équations ajoute, puis à préparer, estimer, critiquer, reproduire et défendre une analyse de chemins. Le parcours traite des variables observées continues, avec observations indépendantes et sans cycle dirigé. Les limites de cette portée sont explicites.

## Moteur statistique

Les pentes b retrouvent les unités originales, avec erreurs-types et intervalles. β et les effets standardisés suivent std.all de lavaan, calculé à partir des variances impliquées. La convention est commune au diagramme, à la décomposition, au bootstrap et aux réplications.

L'estimation native propose ML et MLR, cas complets ou FIML, dans une vraisemblance jointe : fixed.x=FALSE, meanstructure=TRUE, auto.cov.y=FALSE. Les variables exogènes qui émettent au moins une flèche forment un bloc librement corrélé. Les variables entièrement isolées ont moyennes et variances libres, avec covariances nulles vers les autres variables. Cette convention particulière de l'éditeur est affichée dans l'enseignement.

Les modèles avec erreurs corrélées utilisent lavaan. La voie MCO rapide est réservée aux cas où elle est exacte et a été confrontée au moteur natif. Convergence, identification numérique locale, paramètres finis et admissibilité sont vérifiés; les échecs ne sont pas comptés comme des estimations valides. Un bow n'est plus rejeté par une règle générale. Le diagnostic local ne garantit pas l'unicité globale de toute spécification complexe.

Les comparaisons examinent les contraintes complètes. La preuve prend en charge les DAG gaussiens correspondants, certains blocs d'erreurs corrélées avec parents communs et les restrictions paramétriques à zéro démontrables. Les configurations hors périmètre restent indéterminées. Les tests de différence autorisés passent par lavTestLRT, avec sa correction native pour MLR. Une égalité de χ² sur un échantillon ne prouve pas une équivalence.

Les effets qui s'annulent sont conservés. Le bootstrap garde les paramètres demandés, les tirages valides et les échecs. Sous 80 % de réussite, les IC ne sont pas publiés : c'est un seuil opérationnel, pas une garantie de couverture. En présence d'échecs, les IC sont conditionnels aux ajustements valides.

Les réplications utilisent la cible de population du modèle candidat. Les taux de rejet, couverture, biais, dispersion, dénominateurs, échecs et incertitudes Monte-Carlo sont conservés. L'inférence des effets indirects en planification utilise Wald/delta sur l'échelle originale; elle est distincte du bootstrap percentile d'une analyse individuelle.

## Application et reproductibilité

Le jeu de données analysé est un instantané identifié par une empreinte de contenu. N et graine saisis restent en attente jusqu'à leur application. Tirer un nouvel échantillon produit une graine visible et réutilisable. Bootstrap et réplications possèdent leurs graines et signatures; les résultats périmés sont signalés et exclus des sorties courantes.

La gestion des cinq mémoires, l'annulation avancée, la révélation du générateur, les missions et les comparaisons ont été corrigées. Les tableaux descriptifs par paires disponibles restent distincts des paramètres estimés par le modèle sous FIML.

L'import CSV contrôle noms, types, constantes, valeurs non finies et données manquantes. Les décisions peuvent être annotées. Le dossier ZIP conserve données numériques exactes, modèle, options, résultats courants, journaux, versions et copie du moteur. Le script rejouer.R réestime le modèle hors interface, compare les coefficients et peut refaire bootstrap et réplications archivés. La restauration dans l'application lit uniquement des données déclaratives; elle ne charge aucun code arbitraire du ZIP.

## Manuel et enseignement

Les dix chapitres fondamentaux, le parcours initial, les exercices corrigés et les six annexes sont conservés. Les explications ont été corrigées sur les échelles, l'ajustement, les contraintes, la médiation, les covariables, les erreurs corrélées et la simulation. Le tableau des IC totaux possède maintenant une borne propre à chaque ligne; un test protège ce formatage.

Les résultats de référence sont recalculés avec le même moteur. La clé du cache inclut moteur, code de calcul, versions et profil. Les anciennes captures ne sont plus insérées; les figures sont recalculées et accompagnées de textes alternatifs. L'édition publiée est produite en HTML et PDF, avec le profil full.

Trois modules ajoutés : de la question au protocole; décisions sur les données et l'estimation; étude reproductible et rédaction. Six expériences conduisent des unités à la saturation, à l'annulation des voies, au collider, à la puissance et à la validation indépendante.

Le projet intégrateur contient deux cohortes synthétiques indépendantes de 600 personnes, un dictionnaire, un protocole, un journal, un modèle initial et un script étudiant. Le dossier enseignant réunit générateur, données complètes de contrôle, analyses de référence, corrigé et grille sur 100 points. La grille doit encore être essayée avec des étudiants pour évaluer difficulté, durée et compréhension réelle.

## Traçabilité et portée des vérifications

MATRICE_CORRECTIONS.csv relie les 24 priorités de l'audit aux changements et vérifications. VALIDATION.md décrit l'environnement effectivement utilisé et les limites. Les scripts de validation restent fournis pour Windows et pour les évolutions futures. La réussite des tests techniques ne constitue ni une mesure d'efficacité pédagogique ni une garantie d'acceptation d'un article.

Les sources originales ont été conservées séparément pendant la révision. Cette livraison ne déploie rien sur le serveur de l'auteur.

## Documentation de référence

- Estimation et données manquantes dans lavaan : https://lavaan.ugent.be/tutorial/est.html
- Manuel de référence lavaan : https://cran.r-project.org/web/packages/lavaan/refman/lavaan.html
- Les références scientifiques complètes du parcours se trouvent dans Manuel/references.bib et dans la bibliographie du livre.
