# Manuel simPath — édition révisée du 27 novembre 2026

## Contenu et séparation des destinataires

Le livre contient un parcours de première analyse, dix chapitres fondamentaux,
trente exercices corrigés, trois modules de transfert à la recherche, six annexes
et une bibliographie. Six expériences « déclic » relient régression, modèles de
chemins et jugement scientifique. Les trois modules supplémentaires développent
le protocole, les décisions sur les données et l'étude reproductible; ils ne
remplacent pas les dix chapitres.

Le dossier voisin `materiel_recherche/` contient deux échantillons synthétiques
indépendants de 600 personnes, un dictionnaire, un protocole, un journal, des
scripts d'analyse et les six expériences. Son dossier `enseignant/` contient le
générateur, les données complètes de contrôle, le corrigé et la grille sur 100.
Il doit être séparé de la distribution étudiante avant le débriefing. Les
étudiants ne consultent pas `validation.csv` avant de fixer leur modèle.

## Ce qui est calculé, ce qui est défini

Les tableaux et figures du livre sont recalculés à partir du moteur de
l'application, copié dans `moteur/global.R`. Les réglages des scénarios sont,
sauf indication contraire, N = 400, graine des données 2026, ML et données
complètes. Les paramètres choisis pour une expérience sont identifiés comme
paramètres du générateur; ils ne sont pas présentés comme des résultats
empiriques. Les études tirées de matrices publiées utilisent des
pseudo-observations et ne reconstituent pas les observations originales.

Avant la reconstruction, synchroniser `../global.R` vers `moteur/global.R`.
`valider-manuel.R` refuse une divergence entre ces deux fichiers. `_common.R`
prend en charge les analyses de référence. La clé du cache inclut le moteur,
le fichier `_common.R`, la version de R, celle de lavaan, le profil de calcul
et `REF_VERSION`. Le gel Quarto est désactivé (`freeze: false`) afin qu'une
ancienne sortie de chapitre ne masque pas une modification du moteur.

Le profil `full`, utilisé par défaut, effectue 1 000 rééchantillonnages pour
les tableaux bootstrap et jusqu'à 500 réplications par condition pour les
illustrations du livre. Le profil `smoke` limite ces nombres à 50 et 30 : il
sert uniquement à vérifier la compilation. Il utilise un cache distinct,
`_reference-smoke.rds`, et imprime un avertissement dans le livre. **Ne pas
diffuser une compilation smoke comme édition scientifique finale.**

## Dépendances et reconstruction

Il faut R, les dépendances de l'application (dont lavaan, MASS, Shiny et
jsonlite), ainsi que ggplot2, knitr et rmarkdown. `ragg` est facultatif : le
livre utilise le périphérique PNG de R lorsqu'il est absent. La compilation
requiert Quarto; le PDF requiert une distribution TeX avec XeLaTeX et les
polices DejaVu définies dans `_quarto.yml`.

Depuis le dossier `Manuel`, après synchronisation du moteur :

```text
Rscript valider-manuel.R
quarto render
```

Essai rapide sous PowerShell, suivi d'un retour explicite au profil complet :

```powershell
$env:SIMPATH_MANUAL_PROFILE = "smoke"
Rscript valider-manuel.R --rapide
quarto render --to html
$env:SIMPATH_MANUAL_PROFILE = "full"
Rscript valider-manuel.R
quarto render
```

Sous bash, on peut préfixer une commande par
`SIMPATH_MANUAL_PROFILE=smoke` ou `SIMPATH_MANUAL_PROFILE=full`. Si Rscript
n'est pas dans le PATH sous Windows, utiliser le chemin complet vers
`Rscript.exe` avec l'opérateur `&` de PowerShell. Les messages du validateur
et les versions réellement utilisées doivent être conservés avec la livraison.
Une validation des sources ne remplace pas l'examen visuel des deux formats.

## Vérifications du validateur

Le script vérifie la présence des chapitres, l'analyse syntaxique des blocs R,
la cohérence des deux copies du moteur, les analyses de référence valides,
le comptage conjoint des moments et paramètres, les coefficients dans leurs
unités originales et le formatage vectoriel des intervalles de confiance.
Ce dernier contrôle protège notamment le tableau 5.1 contre le recyclage d'un
seul IC sur toutes les lignes. Les tests statistiques complets du moteur et
les tests de l'application restent distincts.

## Figures, captures et publication

Les anciennes captures d'interface ne sont plus insérées dans les chapitres.
Les figures importantes sont recalculées et possèdent une description
alternative. Les fichiers de captures de l’ancienne édition restent dans l’archive
originale; ils ne font pas partie de cette livraison révisée. Toute nouvelle capture doit correspondre à l'état précis du modèle,
des données et des options décrit par le texte.

La couverture PDF est reconstruite depuis `cover.tex`. Le répertoire `_book/`
doit contenir uniquement les produits de la reconstruction courante avant
publication. Un ancien PDF, EPUB ou fichier TeX copié de l'édition précédente
ne doit pas être annoncé comme révisé. La configuration de cette édition produit HTML et PDF. Aucun EPUB révisé n'est proposé.

Les liens du manuel vers l'application utilisent des paramètres d'adresse
(`?onglet=construire&scen=plage&avance=1`). Publier les fichiers applicatifs
révisés et le livre ensemble pour que les libellés et les options correspondent.
Adresses prévues : manuel `https://dcstats.org/simPath/`, application
`https://shiny.dcstats.org/simPath/`. La validation locale ne publie rien sur
ces serveurs.
