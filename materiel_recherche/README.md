# simPath — Kit de transfert à la recherche

Ce kit accompagne les trois modules pratiques du manuel révisé. Les données sont synthétiques. Il sert à apprendre à définir une question, justifier une analyse, examiner ses limites et la reproduire. Il ne garantit pas qu'un article sera accepté.

## Dossiers

Pour une lecture mise en page, ouvrir `etudiant/DEMARRER.html`. Le cahier réservé à l'enseignant se trouve dans `enseignant/CAHIER_ENSEIGNANT.html`. Les textes sources restent modifiables.

- `etudiant/` : énoncé, deux CSV indépendants, dictionnaire, protocole, journal, modèle initial et script d'analyse. Commencer par l'énoncé et le protocole; ne pas ouvrir la validation avant d'avoir fixé le modèle.
- `experiences/` : six expériences déclics, autonomes, en R. Chacune conserve ses résultats dans `sorties/experiences/`.
- `enseignant/` : générateur, données complètes de contrôle, corrigé argumenté, analyse de référence et grille sur 100. À conserver hors du dossier remis aux étudiants avant le débriefing.
- `sorties/` : résultats produits par les scripts, jamais des valeurs garanties pour toutes les versions et tous les réglages.

## Démarrer dans R

Il faut R et lavaan; les graphiques des expériences utilisent R de base. Depuis ce dossier :

```r
install.packages("lavaan") # une seule fois si nécessaire
source("experiences/01-echelles.R", chdir=TRUE)
```

Depuis un terminal :

```
Rscript experiences/01-echelles.R
Rscript experiences/05-puissance.R
Rscript etudiant/analyser-projet.R
```

Pour exécuter toutes les expériences : `Rscript executer-experiences.R`. Les valeurs par défaut sont 200 réplications par N pour l'expérience 5 et 1 000 rééchantillonnages pour l'expérience 3. Des variables d'environnement `SIMPATH_EXPERIENCE_R` et `SIMPATH_EXPERIENCE_B` permettent un essai technique plus court; une simulation raccourcie doit être présentée comme telle.

Le script étudiant analyse seulement le développement par défaut. Une fois le protocole de validation écrit et le modèle figé dans `etudiant/modele-retenu.lav`, lancer `Rscript etudiant/analyser-projet.R --validation`. Il n'ajoute aucune flèche automatiquement.

## Séparation pédagogique

Le générateur et le corrigé expliquent les choix du cas et les valeurs définies dans la population. Leur consultation prématurée transforme une épreuve de raisonnement en recherche de la réponse. L'enseignant peut remettre seulement `etudiant/` et `experiences/` avec le manuel, puis ouvrir le dossier enseignant au débriefing.

Les fichiers `developpement.csv` et `validation.csv` peuvent être importés dans simPath. Le logiciel ne connaît pas leur générateur : La vérité et les missions des scénarios ne s'appliquent pas. Le script R permet de refaire les analyses et sensibilités hors interface.

## Avant et après chaque expérience

Avant l'exécution, écrire une prédiction : quel coefficient, quelle incertitude
ou quelle conclusion devrait changer ? Après l'exécution, comparer la prédiction
aux fichiers produits, puis formuler une règle transférable et sa limite.

| Script | Déclic recherché | Trace de réussite |
|---|---|---|
| `01-echelles.R` | Régression et modèle de chemins partagent certaines pentes; les unités modifient b | Une phrase exacte avec b, une avec β et une comparaison des ajustements |
| `02-saturation.R` | Un ajustement parfait peut accompagner des histoires opposées | Expliquer 0 ddl et identifier l'information extérieure aux données nécessaire pour choisir |
| `03-annulation.R` | Un total proche de zéro peut combiner des voies opposées | Présenter direct, indirect et total avec IC sans filtrer la paire sur le total |
| `04-collider.R` | Une variable de contrôle peut créer une association | Distinguer association marginale, ajustement et sélection, puis justifier l'ensemble d'ajustement |
| `05-puissance.R` | Puissance et couverture demandent une inférence dans chaque réplication | Rapporter cible, méthode, dénominateur valide, échecs, puissance, couverture et incertitude Monte-Carlo |
| `06-explorer-valider.R` | Un résultat sélectionné demande une épreuve indépendante | Conserver la même décision dans B, montrer les deux résultats et qualifier l'exploration |

Les scripts utilisent les graines annoncées dans leur code. Le changement d'une
graine doit être conservé dans le dossier de reproduction; ne choisir que les
tirages qui montrent le résultat attendu annulerait précisément la leçon.
