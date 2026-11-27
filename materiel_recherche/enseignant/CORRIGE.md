# Corrigé enseignant — à ouvrir après la remise

## Ce que le générateur définit

Les deux cohortes proviennent du même système linéaire gaussien, avec erreurs indépendantes. Les variables de population ont variance 1 avant remise aux échelles du dictionnaire. Charge et Autonomie corrèlent à −0,20. Les pentes de population standardisées sont : Charge → Stress : 0,50; Autonomie → Stress : −0,30; Stress → Épuisement : 0,55; Charge → Épuisement : 0,15; Épuisement → Intention : 0,50; Autonomie → Intention : −0,20. Le chemin Charge→Épuisement est absent du modèle initial proposé. Les moyennes/SD utilisées ne sont pas les moments exacts de chaque échantillon.

Les manquants de l'épuisement dépendent de l'autonomie observée; ceux de l'intention dépendent de la charge observée. Il s'agit donc d'un mécanisme MAR conditionnel à ces variables dans la génération. Le CSV seul ne permet pas de démontrer cette hypothèse. Les données complètes de contrôle sont conservées pour l'enseignant et ne doivent pas être utilisées dans l'analyse étudiante.

Le générateur R fixe les graines indépendantes et exporte leur session et les empreintes des fichiers. Les échantillons ne sont pas calibrés pour produire une p particulière. Les résultats de référence sont recalculés par `corrige-analyse.R`; ils ne doivent pas être recopiés comme des résultats universels.

## Attentes par étape

**Question et protocole.** L'étudiant nomme l'association totale et la composante indirecte visées, la population et les unités. Le rôle de Charge est justifié. Le calendrier T1–T4 ne suffit pas à établir une interprétation causale; la confusion, la sélection et la mesure restent discutées. Le plan de validation est écrit avant accès au second fichier.

**Données.** Les données sont décrites, les manquants quantifiés et les codes contrôlés. L'étudiant ne doit ni remplacer les cellules vides par zéro ni sélectionner des cas uniquement pour obtenir une p souhaitée. Les scores sont considérés continus dans ce cas didactique, sans imposer une distribution de comptage.

**Analyse initiale.** Le modèle initial peut montrer des écarts dus au chemin Charge → Épuisement absent. Il faut lire diagnostics et incertitudes, pas seulement chercher une case verte. L'ajout de ce chemin est théoriquement plausible (charge produisant une fatigue non représentée par le stress mesuré) et améliore les restrictions de covariance du modèle; découvert après examen des données, il reste exploratoire.

**Effets.** Dans la population standardisée, l'indirect d'Autonomie via Stress et Épuisement vaut −0,30 × 0,55 × 0,50 = −0,0825; le total vaut −0,2825. Le total de Charge sur Intention est 0,50 × 0,55 × 0,50 + 0,15 × 0,50 = 0,2125. Ce sont des valeurs définies dans le générateur, pas les estimations attendues exactement. Les effets non standardisés changent avec les SD; le script de référence les calcule dans les unités originales.

**Sensibilités.** ML/MLR ou cas complets/FIML répondent à des questions d'inférence et d'information différentes. Le changement de personnes analysées interdit de présenter une simple différence de χ² comme test de la seule méthode. Un accord ne prouve pas MAR; une divergence appelle une discussion, pas la sélection du résultat préféré.

**Validation.** L'analyse B utilise le modèle et les effets fixés. Si des estimations diffèrent, on les présente avec leurs IC; significatif dans A et non significatif dans B n'est pas un test de différence entre A et B. Une nouvelle sélection dans B compromet son rôle de validation.

**Conclusion.** Une copie solide distingue modèle statistique, générateur connu de l'enseignant et monde réel. Elle ne prétend pas qu'une intervention sur l'autonomie aura nécessairement l'effet estimé. Des graphes alternatifs peuvent rester compatibles; l'ordre temporel et des mesures supplémentaires sont discutés.

## Variantes recevables

Un modèle initial contenant déjà Charge→Épuisement est recevable s'il est justifié avant résultats; il n'a alors pas le statut de découverte. Une analyse principalement associative, avec portée causale limitée, est recevable. Une conclusion d'imprécision est recevable si elle explique ce que l'IC permet et ne permet pas de conclure. La note ne dépend pas de la récupération parfaite des six flèches.

## Erreurs révélatrices à reprendre

Choisir les covariables par leurs p; appeler total une pente après ajustement sur tous les médiateurs; parler de médiation complète parce que le direct est non significatif; soustraire des χ² robustes; présenter un modèle saturé comme confirmé; ouvrir B pour choisir la meilleure modification; omettre les échecs; utiliser les données complètes enseignant; livrer un rapport sans modèle ni options.

## Débriefing

Ouvrir le générateur seulement après discussion des dossiers. Comparer ce qui pouvait être appris des données, ce qui venait du protocole et ce qui était invérifiable. Montrer que connaître le générateur permet d'évaluer des performances de simulation, mais que cette information n'existe pas dans une recherche observationnelle ordinaire. Le but est de mieux juger les preuves, pas de croire que toute base cache une réponse unique récupérable.
