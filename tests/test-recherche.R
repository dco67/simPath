# À lancer depuis la racine : Rscript tests/test-recherche.R
# Tests d'intégrité des données, du projet et du rejeu dans un autre processus.
source("global.R", encoding = "UTF-8")
source("recherche.R", encoding = "UTF-8")
f <- tempfile("simpath-recherche-tests-"); dir.create(f)
on.exit_cleanup <- function() unlink(f, recursive = TRUE)
assert <- function(ok, txt) {
  if (!isTRUE(ok)) stop(txt, call. = FALSE)
  cat("PASS", txt, "\n")
}
set.seed(1234)
d <- data.frame(X = rnorm(80), M = rnorm(80), Y = rnorm(80))
d$M <- .4 * d$X + d$M
d$Y <- .25 * d$X + .5 * d$M + d$Y
d$X[1:4] <- c(.1, pi, 1e-12, -sqrt(2))
csv <- file.path(f, "donnees.csv")
.sp_csv_exact(d, csv)
r <- importer_csv_simpath(csv, sep = ",", dec = ".")
assert(r$ok && identical(empreinte_donnees_simpath(d), empreinte_donnees_simpath(r$data)),
       "CSV : conservation exacte des nombres et de l'empreinte")
d_na <- d; d_na$Y[3] <- NA
.sp_csv_exact(d_na, csv)
r <- importer_csv_simpath(csv, sep = ",", dec = ".")
assert(r$ok && r$metadata$missing_count == 1 &&
       identical(empreinte_donnees_simpath(d_na), empreinte_donnees_simpath(r$data)),
       "CSV : manquants conservés, sans suppression silencieuse")
bad <- d; bad$Groupe <- rep(c("a", "b"), 40)
utils::write.csv(bad, csv, row.names = FALSE)
assert(!importer_csv_simpath(csv, ",", ".")$ok, "CSV : refus des variables de texte")
bad <- d; bad$X <- 2
utils::write.csv(bad, csv, row.names = FALSE)
assert(!importer_csv_simpath(csv, ",", ".")$ok, "CSV : refus d'une variable constante")
bad <- d; names(bad) <- c("Qualité sommeil", "M", "Y")
utils::write.csv(bad, csv, row.names = FALSE)
r <- importer_csv_simpath(csv, ",", ".")
assert(r$ok && names(r$data)[1] == "Qualite_sommeil" &&
       r$metadata$column_mapping$nom_original[1] == "Qualité sommeil",
       "CSV : normalisation des noms documentée")
bad <- d; names(bad) <- c("A-b", "A b", "Y")
utils::write.csv(bad, csv, row.names = FALSE)
assert(!importer_csv_simpath(csv, ",", ".")$ok, "CSV : refus de collisions de noms")

edges <- data.frame(de = c("X", "X", "M"), vers = c("M", "Y", "Y"))
model <- list(edges = edges, covs = COV_VIDE, variables = names(d))
res <- ajuster_chemins(d, edges, names(d))
assert(res$ok, "Estimation de référence avant export")
a <- list(data = d, data_meta = list(origin = "import", filename = "etude.csv"),
          scenario = list(titre = "Test", vars = data.frame(nom = names(d))),
          model = model, options = list(estimator = "ML", missing = "listwise"),
          fit = res, decisions = data.frame(date = "2026-11-27", decision = "Modèle annoncé avant analyse"),
          journal = data.frame(action = "Modèle initial"))
project <- file.path(f, "projet.zip")
exporter_dossier_simpath(project, a)
p <- importer_projet_simpath(project)
assert(p$ok && identical(empreinte_donnees_simpath(d), empreinte_donnees_simpath(p$analyse$data)),
       "ZIP : données exactes et empreinte restaurées")
assert(identical(p$analyse$model$edges, edges) &&
       p$analyse$decisions$decision[1] == a$decisions$decision[1],
       "ZIP : modèle et décisions restaurés")
out <- file.path(f, "extrait"); dir.create(out)
utils::unzip(project, exdir = out)
assert(all(file.exists(file.path(out, c("rejouer.R", "moteur/global.R",
  "moteur/recherche.R", "resultats/parametres.csv", "sessionInfo.txt")))),
  "ZIP : script, moteur, résultats et versions inclus")
rs <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
log <- file.path(f, "rejeu.log")
status <- system2(rs, c("--vanilla", shQuote(file.path(out, "rejouer.R"))), stdout = log, stderr = log)
if (status != 0) cat(readLines(log), sep = "\n")
assert(status == 0 && file.exists(file.path(out, "rejeu/parametres.csv")),
       "Rejeu : exécution indépendante réussie")
actual <- utils::read.csv(file.path(out, "rejeu/parametres.csv"))
assert(isTRUE(all.equal(actual$est, res$pe$est, tolerance = 1e-10)), "Rejeu : coefficients reproduits")
manifest <- jsonlite::fromJSON(file.path(out, "projet.json"))
manifest$schema <- 999L; .sp_json(manifest, file.path(out, "projet.json"))
assert(!importer_projet_simpath(out)$ok, "Projet : refus d'un schéma inconnu")
manifest$schema <- SIMPATH_PROJECT_SCHEMA; .sp_json(manifest, file.path(out, "projet.json"))
changed <- d; changed$X[1] <- changed$X[1] + 1
.sp_csv_exact(changed, file.path(out, "donnees.csv"))
assert(!importer_projet_simpath(out)$ok, "Projet : détection d'une modification des données")
.sp_csv_exact(d, file.path(out, "donnees.csv"))
model$edges <- data.frame(de = c("X", "M"), vers = c("M", "X"))
.sp_json(model, file.path(out, "modele.json"))
assert(!importer_projet_simpath(out)$ok, "Projet : refus d'une boucle")

# Le dossier doit reproduire aussi les calculs auxiliaires actuellement valides.
sc <- SCENARIOS$formation
ds <- simuler_donnees("formation", 80, 13)
es <- sc$vrai[, c("de", "vers")]
rp <- repliquer("formation", es, names(ds), 80, R = 3, graine = 51)
rp$scenario_id <- "formation"
eff <- decomposer_effets(ds, es, B_boot = 12, graine = 52)
a2 <- list(data = ds, data_meta = list(origin = "simulation", scenario_id = "formation", seed = 13),
  scenario = sc, model = list(edges = es, covs = COV_VIDE, variables = names(ds)),
  options = list(estimator = "ML", missing = "listwise"), fit = ajuster_chemins(ds, es),
  effects = eff, replications = rp)
project2 <- file.path(f, "calculs.zip")
exporter_dossier_simpath(project2, a2)
p2 <- importer_projet_simpath(project2)
assert(p2$ok && p2$analyse$bootstrap$seed == 52 && p2$analyse$replications$seed == 51,
       "ZIP : graines distinctes du bootstrap et des réplications conservées")
out2 <- file.path(f, "calculs"); dir.create(out2); utils::unzip(project2, exdir = out2)
status <- system2(rs, c("--vanilla", shQuote(file.path(out2, "rejouer.R"))), stdout = log, stderr = log)
if (status != 0) cat(readLines(log), sep = "\n")
assert(status == 0, "Rejeu : bootstrap et réplications exécutés indépendamment")
actual_eff <- utils::read.csv(file.path(out2, "rejeu/effets.csv"))
assert(all(c("total", "tot_lo", "tot_hi") %in% names(actual_eff)) &&
       length(actual_eff$tot_lo) == nrow(eff) && all(is.finite(actual_eff$tot_lo)) &&
       isTRUE(all.equal(actual_eff$total, eff$total, tolerance = 1e-10)) &&
       isTRUE(all.equal(actual_eff$tot_lo, eff$tot_lo, tolerance = 1e-10)) &&
       isTRUE(all.equal(actual_eff$tot_hi, eff$tot_hi, tolerance = 1e-10)),
       "Rejeu : effets et intervalles reproduits")
actual_rep <- utils::read.csv(file.path(out2, "rejeu/replications_parameter_summary.csv"))
assert(isTRUE(all.equal(actual_rep$mean_beta, rp$parameter_summary$mean_beta, tolerance = 1e-10)),
       "Rejeu : synthèses de réplications reproduites")
cat("Tests de recherche et de reproductibilité terminés.\n")
on.exit_cleanup()
