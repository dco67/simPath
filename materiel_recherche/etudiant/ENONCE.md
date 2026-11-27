# Projet intégrateur — Travail, stress et intention de quitter

## Situation

Une organisation souhaite comprendre comment charge de travail et autonomie initiales sont associées à l'intention de quitter plusieurs mois plus tard. Deux cohortes indépendantes ont été préparées pour cet exercice : 600 personnes dans le développement, 600 dans la validation. Ces données sont entièrement synthétiques; elles représentent une étude observationnelle simplifiée, avec quelques valeurs manquantes.

À T1, charge et autonomie sont mesurées. Le stress est mesuré à T2, l'épuisement à T3 et l'intention de quitter à T4. Les personnes ne sont pas randomisées à un niveau d'autonomie ou de charge. Les scores sont traités comme continus pour l'exercice; il n'existe pas de modèle latent dans le fichier. Une ligne correspond à une personne, indépendante des autres dans ce cas didactique.

## Question principale

Comment l'autonomie à T1 est-elle associée à l'intention de quitter à T4, et quelle composante de cette relation est représentée par la chaîne stress à T2 puis épuisement à T3, après prise en compte de la charge initiale ? Une question secondaire concerne la relation entre charge et intention de quitter.

Le modèle initial de travail propose Charge/Autonomie→Stress→Épuisement→Intention, avec un lien direct Autonomie→Intention et une covariance Charge↔Autonomie. Il est fourni comme point de départ à discuter; il ne constitue pas la réponse. Vous pouvez proposer une autre spécification initiale si elle est justifiée avant de consulter les résultats.

## Étapes

1. Lire le dictionnaire et compléter le protocole. Définir effet principal, population, unités, covariables, hypothèses et plan de validation.
2. Importer `developpement.csv`. Vérifier types, plages, manquants et relations. Consigner les exclusions et transformations éventuelles.
3. Estimer le modèle initial avec les options annoncées. Examiner identification, convergence, admissibilité et incertitude avant les conclusions.
4. Évaluer ajustement et diagnostics. Toute modification doit être notée avec sa raison, son statut exploratoire et ce qu'elle change dans la quantité visée.
5. Examiner au moins une sensibilité portant sur une hypothèse importante, par exemple cas complets/FIML ou la présence d'un chemin substantiellement plausible.
6. Fixer le modèle et les effets à vérifier. Sauvegarder cette décision avant d'ouvrir `validation.csv`.
7. Réestimer sur la validation. Présenter concordances et divergences sans recommencer la sélection des chemins.
8. Rédiger le rapport, fournir les fichiers de reproduction et répondre à deux objections d'un évaluateur.

## Livrables

Un protocole d'une à deux pages; le journal; un rapport de 2 500 à 4 000 mots; tableaux des estimations et IC; graphe initial et final; dossier reproductible et script; réponse de 500 mots à deux objections. Mentionner versions, méthodes et graines. Le code peut être adapté; chaque modification pertinente doit être compréhensible.

## Questions pour l'évaluateur

- Le plan longitudinal suffit-il à interpréter les chemins causalement ?
- Pourquoi ajuster la charge et pourquoi ne pas ajuster chaque variable de la même façon pour tous les effets ?
- Une absence de significativité du direct prouve-t-elle une médiation complète ?
- Les données manquantes peuvent-elles menacer vos conclusions ?
- Pourquoi la validation apporte-t-elle une information différente d'une amélioration de l'ajustement sur le développement ?

La note porte sur le raisonnement, la validité des méthodes, l'incertitude et la transparence. Le nombre de flèches significatives et la concordance exacte avec un générateur caché ne sont pas des critères suffisants.
