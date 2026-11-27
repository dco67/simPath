# Contrôles du contenu livré, sans lancer l'interface ni reconstruire le livre.
# Depuis la racine de simPath : Rscript revision/verifier-livraison.R
pass <- function(x) cat("PASS", x, "\n")
req <- c("app.R", "global.R", "recherche.R", "README.md",
  "Manuel/_quarto.yml", "Manuel/_common.R", "Manuel/moteur/global.R",
  "Manuel/valider-manuel.R", "tests/test-statistics.R", "tests/test-workflow.R",
  "tests/test-recherche.R", "materiel_recherche/README.md")
stopifnot(all(file.exists(req)))
pass("fichiers d'application, de manuel et de validation présents")
stopifnot(unname(tools::md5sum("global.R")) == unname(tools::md5sum("Manuel/moteur/global.R")))
pass("moteur du livre identique octet pour octet à celui de l'application")
rfiles <- unique(c(c("app.R", "global.R", "recherche.R"),
  list.files("tests", pattern = "[.]R$", full.names = TRUE),
  list.files("revision", pattern = "[.]R$", full.names = TRUE),
  list.files("materiel_recherche", pattern = "[.]R$", full.names = TRUE, recursive = TRUE)))
for (f in rfiles) parse(file = f, encoding = "UTF-8")
pass(paste(length(rfiles), "scripts R analysés syntaxiquement"))
qmd <- list.files("Manuel", pattern = "[.]qmd$", recursive = TRUE, full.names = TRUE)
qmd <- qmd[!grepl("/_book/", qmd, fixed = TRUE)]
stopifnot(length(qmd) == 22L)
config <- readLines("Manuel/_quarto.yml", encoding = "UTF-8", warn = FALSE)
stopifnot(any(grepl("freeze: false", config, fixed = TRUE)))
pass("22 sources du livre et gel des anciennes sorties désactivé")
kit <- "materiel_recherche"
needed <- c("etudiant/ENONCE.md", "etudiant/dictionnaire.csv", "etudiant/protocole.md",
  "etudiant/journal-decisions.csv", "etudiant/analyser-projet.R", "etudiant/modele-initial.lav",
  "etudiant/developpement.csv", "etudiant/validation.csv",
  "enseignant/CORRIGE.md", "enseignant/GRILLE-100.md", "enseignant/generer-donnees.R",
  "enseignant/corrige-analyse.R", "executer-experiences.R")
stopifnot(all(file.exists(file.path(kit, needed))))
stopifnot(length(list.files(file.path(kit, "experiences"), pattern = "^[0-9]{2}-.*[.]R$")) == 6L)
a <- read.csv(file.path(kit, "etudiant/developpement.csv"))
b <- read.csv(file.path(kit, "etudiant/validation.csv"))
stopifnot(nrow(a) == 600L, nrow(b) == 600L, identical(names(a), names(b)), !identical(a, b))
pass("deux échantillons distincts de 600 observations, six expériences et corrigé séparé")
cat("Contrôle de livraison terminé. Il ne remplace ni les tests statistiques ni la recette navigateur.\n")
