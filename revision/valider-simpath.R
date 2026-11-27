#!/usr/bin/env Rscript
# Exécuter depuis la racine de simPath. Aucun paquet installé automatiquement.
args <- commandArgs(trailingOnly = TRUE)
root <- normalizePath(".", winslash = "/", mustWork = TRUE)
stopifnot(file.exists("app.R"), file.exists("global.R"), file.exists("recherche.R"))
logdir <- file.path(root, "revision", paste0("validation-", format(Sys.time(), "%Y%m%d-%H%M%S")))
dir.create(logdir, recursive = TRUE, showWarnings = FALSE)
writeLines(capture.output(sessionInfo()), file.path(logdir, "sessionInfo.txt"))
paquets <- c("lavaan", "shiny", "bslib", "ggplot2", "DT", "MASS", "jsonlite", "digest", "zip", "knitr", "rmarkdown")
versions <- data.frame(package = paquets, version = vapply(paquets, function(p)
  if (requireNamespace(p, quietly = TRUE)) as.character(packageVersion(p)) else "ABSENT", character(1)))
write.csv(versions, file.path(logdir, "packages.csv"), row.names = FALSE)
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
suites <- c("tests/test-statistics.R", "tests/test-workflow.R", "tests/test-recherche.R")
if (file.exists("revision/verifier-livraison.R")) suites <- c(suites, "revision/verifier-livraison.R")
if ("--complet" %in% args) {
  Sys.setenv(SIMPATH_MANUAL_PROFILE = "full")
  suites <- c(suites, "Manuel/valider-manuel.R")
}
resultats <- data.frame(suite = character(), statut = character(), code = integer(), log = character())
for (s in suites) {
  journal <- file.path(logdir, sub("[.]R$", ".log", basename(s)))
  cat("Exécution :", s, "...\n"); flush.console()
  code <- if (!file.exists(s)) 2L else tryCatch(system2(rscript, c("--vanilla", shQuote(s)),
    stdout = journal, stderr = journal), error = function(e) { writeLines(conditionMessage(e), journal); 127L })
  if (!file.exists(journal)) writeLines("Script absent ou non exécuté.", journal)
  statut <- if (identical(as.integer(code), 0L)) "PASS" else "FAIL"
  resultats <- rbind(resultats, data.frame(suite = s, statut = statut, code = code, log = basename(journal)))
  cat(statut, "|", journal, "\n"); flush.console()
}
if ("--complet" %in% args) {
  q <- Sys.which("quarto"); journal <- file.path(logdir, "quarto.log")
  cat("Reconstruction Quarto du manuel...\n"); flush.console()
  code <- if (!nzchar(q)) { writeLines("Quarto absent du PATH.", journal); 127L } else
    tryCatch(system2(q, c("render", shQuote(file.path(root, "Manuel"))), stdout = journal, stderr = journal),
      error = function(e) { writeLines(conditionMessage(e), journal); 127L })
  statut <- if (identical(as.integer(code), 0L)) "PASS" else "FAIL"
  resultats <- rbind(resultats, data.frame(suite = "quarto render Manuel", statut = statut, code = code, log = basename(journal)))
  cat(statut, "|", journal, "\n")
}
write.csv(resultats, file.path(logdir, "summary.csv"), row.names = FALSE)
cat("Journaux :", logdir, "\n")
if (any(resultats$statut != "PASS")) quit(status = 1L)
cat("Tous les contrôles demandés ont réussi. Voir revision/VALIDATION.md pour leur portée.\n")
