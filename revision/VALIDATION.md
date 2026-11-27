# simPath 2.0.0 — Bilan de validation

**27 novembre 2026.** Ce bilan concerne les sources de l’application, du manuel et du matériel de cours réunies dans cette livraison. La matrice `MATRICE_CORRECTIONS.csv` relie les 24 priorités de l’audit aux changements et aux vérifications.

## Environnement effectivement exécuté

- Debian GNU/Linux 13, architecture x86_64; **R 4.5.0**, **lavaan 0.7-3**.
- Shiny 1.10.0; bslib 0.12.0; ggplot2 3.5.1; DT 0.34.0; MASS 7.3-65; jsonlite 1.9.1; digest 0.6.37; zip 2.3.2.
- knitr 1.50, rmarkdown 2.29, Quarto 1.11.9; XeLaTeX et polices DejaVu pour le PDF.
- Chromium Headless **156.0.8078.79**, navigateur neuf, pour la recette de l’application et des pages HTML.

Les fichiers `sessionInfo.txt` et `packages.csv` du dernier dossier de validation donnent le détail. Les essais n’ont pas été exécutés dans le Windows de l’auteur, ni sur le serveur public.

## Tests R

La commande `Rscript revision/valider-simpath.R --complet` lance les cinq contrôles R et reconstruit le livre. Les journaux sont conservés sous `validation-linux/`. Après cette recette complète, des retouches de pagination et de formulations dans les annexes ont donné lieu à une dernière reconstruction des deux formats (`quarto-finition.log`), au contrôle du manuel et à la vérification du PDF final. Les sources de calcul de l’application sont restées inchangées depuis les tests R.

| Contrôle | Résultat constaté | Ce qui est vérifié |
|---|---|---|
| `tests/test-statistics.R` | **14 groupes PASS** | Parité du moteur rapide ML avec lavaan sur les cinq scénarios; unités b et std.all; changement d’unité; emboîtement et équivalence; compensation d’effets; bow identifié ou non; admissibilité; cible du candidat; MLR; FIML; échecs bootstrap; puissance, couverture et incertitude Monte-Carlo |
| `tests/test-workflow.R` | **10 groupes PASS** | Serveur Shiny réel sous testServer; données appliquées et graines; nouveau tirage reproductible; invalidation des résultats auxiliaires; cinq mémoires; import; restauration; annulation; contenu courant du rapport |
| `tests/test-recherche.R` | **19 contrôles PASS** | Import numérique exact; noms et valeurs invalides; conservation du modèle et des décisions; intégrité du ZIP; rejeu dans un nouveau processus R; reproduction des coefficients, des effets et de leurs IC; reproduction des synthèses de réplications |
| `revision/verifier-livraison.R` | **5 groupes PASS** | Fichiers requis; moteur du manuel identique octet pour octet à celui de l’application; syntaxe de 19 scripts R; 22 sources Quarto; deux cohortes distinctes de 600 observations; six expériences et dossier enseignant |
| `Manuel/valider-manuel.R` | **Profil full PASS** | 14 ajustements de référence valides; comptage conjoint moments/paramètres/ddl; pentes brutes confrontées à la régression; IC vectoriels ligne par ligne; présence des ressources et absence d’anciennes captures insérées |

Les avertissements attendus des cas extrêmes sont conservés dans les journaux, notamment les différences d’échelle importantes utilisées pour tester l’invariance des calculs. Ils n’ont pas été assimilés à des erreurs d’exécution.

## Recette de l’application dans un navigateur

Les dix contrôles de `recette-navigateur/results.json` ont réussi dans Chromium, au format 1440 × 1100. Les vérifications ont porté sur l’interface effectivement rendue : application d’une graine par le clavier, nouveau tirage et graine renvoyée au champ, calcul bootstrap de 1 000 tirages, téléchargement HTML et ZIP, retrait du bootstrap devenu périmé, import CSV de 400 lignes avec 24 valeurs manquantes, ajustement MLR/FIML, puis restauration du dossier après modification du modèle et des options.

Aucune exception JavaScript, erreur console, erreur HTTP ou sortie Shiny en erreur n’a été relevée dans ce parcours. Des avertissements lavaan sur l’indisponibilité d’indices robustes dans un modèle saturé MLR/FIML restent consignés : l’interface affiche le cas à zéro ddl et ne le transforme pas en test global probant.

L’inspection visuelle a révélé une superposition des chemins d’un modèle importé à trois variables. La disposition a été corrigée, puis le rendu a été revérifié dans le navigateur; la capture `07-import-layout-fixed.png` montre l’état corrigé. La suite serveur a ensuite été repassée sur ces sources.

Cette recette ne couvre pas tous les navigateurs, les téléphones pour l’application, les lecteurs d’écran, la charge multiutilisateur ou les réglages du serveur de déploiement. Le script optionnel `tests/browser-workflow.py` est fourni pour reprendre le parcours.

## Manuel et cahiers

Le livre est reconstruit en **profil full**, avec 1 000 tirages pour ses tableaux bootstrap et jusqu’à 500 réplications par condition. Le cache dépend des sources du moteur et du calcul, des versions de R et lavaan et du profil; le gel Quarto est désactivé. La compilation smoke n’est pas livrée comme édition finale.

**Reconstruction HTML et PDF : PASS.** Le PDF final contient **94 pages**; le site contient **22 pages HTML**. Le contrôle automatique des **1 304 liens internes**, dont **245 ancres**, ne relève aucune erreur. Les 24 vérifications numériques ciblées sur le PDF final ont réussi, notamment les six IC totaux distincts du tableau 5.1.

L’ensemble du premier rendu a été inspecté sur planches, avec agrandissements ciblés. Les problèmes de pagination observés ont été corrigés et les pages touchées revérifiées après la dernière reconstruction. Le tableau 9.1 tient sur une page; les ensembles d’exercices et de scénarios signalés sont regroupés. Aucun texte hors page, renvoi non résolu « ?? » ni caractère de remplacement n’a été détecté dans l’extraction finale. Le bilan visuel et les preuves numériques sont sous `controle-manuel/`.

Le livre HTML a été testé sur sept pages, dans deux dimensions (**1 440 × 1 100 et 390 × 844**, soit **14 vues**). Six clics réels de navigation ont réussi, dont le menu étroit vers le chapitre 11. Aucun débordement global, exception JavaScript ni erreur HTTP locale. Les tableaux denses défilent dans leur propre zone sur petit écran; le défilement du tableau 5.1 a été vérifié. Une police Google Fonts facultative n’a pas été téléchargée dans cet environnement; la police de remplacement reste lisible. Les dernières retouches textuelles des annexes ne changent ni la navigation ni les sept pages de cette recette.

Les anciens fichiers de captures et l’ancien PDF/EPUB ne font pas partie de cette édition. Les diagrammes insérés sont recalculés. Les symboles d’indépendance sont composés en mode mathématique; les boîtes des diagrammes du livre ont été espacées après examen visuel.

Les cahiers étudiant et enseignant ont été ouverts dans Chromium à 1440 × 1100. Le dictionnaire à sept colonnes et la grille à cinq colonnes sont lisibles, sans débordement observé; le corps est à 17 px et les tableaux à 15,3 px. Le bilan et les mesures sont conservés sous `recette-navigateur/cahiers-*`.

## Matériel de recherche exécuté

- Génération de deux cohortes synthétiques indépendantes de **600 personnes**, avec cinq scores observés continus et des valeurs manquantes définies par le générateur.
- Analyse étudiante de la cohorte de développement sous **MLR/FIML**, puis sensibilité sous MLR avec cas complets.
- Analyse initiale et analyse de référence des deux cohortes, comparaisons robustes et fichiers de résultats du corrigé.
- Exécution des **six expériences** : unités, saturation, annulation des effets, collider, puissance/couverture, exploration/validation.
- Expérience d’annulation : **1 000 rééchantillonnages**. Expérience de puissance : **200 réplications pour chacun des N = 80, 200, 500**, soit 600 ajustements; aucun échec sur ce tirage. Tests z et IC delta propres à chaque réplication, avec incertitude Monte-Carlo et dénominateurs explicites.

Les versions et sorties de ces analyses sont conservées dans le matériel enseignant et dans `materiel_recherche/sorties/`. Les résultats de simulation restent ceux de ces graines et réglages; ils ne sont pas promis identiques après un changement volontaire de méthode ou de version.

Le paquet étudiant exclut le générateur, les données complètes de contrôle, le corrigé du projet, la grille de l’enseignant et les sorties déjà calculées. Le livre conserve ses exercices formatifs corrigés. Les deux fichiers de cohortes sont présents pour permettre un travail autonome; l’énoncé exige de fixer le modèle avant d’ouvrir la validation. L’enseignant peut aussi distribuer cette seconde cohorte plus tard.

## Limites scientifiques explicites

L’outil couvre des modèles de chemins sur variables observées continues, avec observations indépendantes, sans cycle dirigé. Il ne remplace pas une analyse adaptée aux variables ordinales endogènes, à la structure multiniveau, aux boucles ou aux variables latentes. Le périmètre de preuve des emboîtements est limité; hors de ce périmètre, le verdict est indéterminé et aucun test de différence injustifié n’est fourni.

Un diagnostic numérique local d’identification ne prouve pas l’unicité globale. Les échecs bootstrap sont rapportés; le seuil opérationnel de 80 % de tirages valides ne garantit pas la couverture et les IC produits en présence d’échecs sont conditionnels aux ajustements valides. La puissance des scénarios concerne leur générateur connu; l’import d’un CSV n’identifie pas la puissance d’une recherche réelle.

## Ce qui reste à vérifier dans le contexte d’usage

1. **Recette Windows et serveur** : démarrer cette édition dans les bibliothèques R utilisées par l’auteur et par Shiny, importer un CSV, exporter/restaurer un dossier, puis vérifier les deux publications. Les commandes sont dans le README; cette livraison n’effectue aucun déploiement.
2. **Essai pédagogique** : observer quelques étudiants pendant le parcours, relever les interprétations erronées persistantes, ajuster temps de travail et difficulté, et calibrer la grille sur des productions réelles. La grille et le contenu sont livrés; leur efficacité avec des étudiants n’a pas encore été mesurée.
3. **Périmètres non testés** : autres navigateurs, accessibilité complète, charge simultanée et cas de recherche en dehors de la portée statistique annoncée.

## Reprendre les contrôles

Depuis la racine de `simPath` :

```text
Rscript revision/valider-simpath.R
Rscript revision/valider-simpath.R --complet
python revision/verifier-html.py
```

La deuxième commande nécessite les dépendances documentaires et Quarto/LaTeX. Le contrôle Python vérifie les fichiers et ancres des liens HTML internes, sans interroger les sites externes. Tout changement de source ultérieur demande de refaire les vérifications qui couvrent le comportement modifié.
