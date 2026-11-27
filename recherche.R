# simPath — données propres, projets déclaratifs et reproduction des analyses.
# Aucune instruction R provenant d'un projet importé n'est exécutée.
SIMPATH_PROJECT_SCHEMA <- 1L

.sp_pkg <- function(p) {
  if (!requireNamespace(p, quietly = TRUE))
    stop("Le paquet R '", p, "' est nécessaire. Installez-le avant cette opération.", call. = FALSE)
}
.sp_default <- function(x, default) if (is.null(x) || !length(x)) default else x

empreinte_donnees_simpath <- function(data) {
  .sp_pkg("digest")
  d <- as.data.frame(lapply(data, as.double), check.names = FALSE)
  names(d) <- enc2utf8(names(data)); rownames(d) <- NULL
  digest::digest(d, algo = "sha256", serialize = TRUE, serializeVersion = 2)
}

.sp_valider_donnees <- function(d, renommer = TRUE) {
  if (!is.data.frame(d) || nrow(d) < 4L || ncol(d) < 2L)
    stop("Il faut au moins quatre observations et deux variables.", call. = FALSE)
  if (ncol(d) > 12L)
    stop("Ce parcours accepte au plus 12 variables observées. Sélectionnez les variables de l'analyse dans votre fichier.", call. = FALSE)
  anciens <- names(d)
  if (anyNA(anciens) || any(!nzchar(trimws(anciens))) || anyDuplicated(anciens))
    stop("Les noms de colonnes doivent être renseignés et distincts.", call. = FALSE)
  nouveaux <- gsub("[^A-Za-z0-9_]", "_", iconv(anciens, to = "ASCII//TRANSLIT"))
  nouveaux[is.na(nouveaux) | !nzchar(nouveaux)] <- "Variable"
  nouveaux <- ifelse(grepl("^[A-Za-z]", nouveaux), nouveaux, paste0("V_", nouveaux))
  if (anyDuplicated(nouveaux))
    stop("Plusieurs noms deviennent identiques après normalisation. Renommez ces colonnes dans le fichier.", call. = FALSE)
  if (!renommer && !identical(anciens, nouveaux))
    stop("Les noms du projet ne respectent pas son schéma.", call. = FALSE)
  noms_texte <- anciens[!vapply(d, is.numeric, logical(1))]
  if (length(noms_texte))
    stop("Variables non numériques : ", paste(noms_texte, collapse = ", "),
         ". Vérifiez séparateur/décimales et retirez les identifiants ou colonnes de texte.", call. = FALSE)
  if (any(vapply(d, function(x) any(is.infinite(x) | is.nan(x)), logical(1))))
    stop("Le fichier contient une valeur infinie ou NaN. Utilisez NA pour une valeur manquante.", call. = FALSE)
  constantes <- anciens[vapply(d, function(x) length(unique(x[!is.na(x)])) < 2L, logical(1))]
  if (length(constantes))
    stop("Variables constantes ou sans données suffisantes : ", paste(constantes, collapse = ", "), ".", call. = FALSE)
  d <- as.data.frame(lapply(d, as.double), check.names = FALSE)
  names(d) <- nouveaux; rownames(d) <- NULL
  list(data = d, mapping = data.frame(nom_original = anciens, nom_modele = nouveaux,
                                    stringsAsFactors = FALSE))
}

importer_csv_simpath <- function(path, sep = ";", dec = ",") {
  tryCatch({
    if (!file.exists(path)) stop("Fichier CSV introuvable.")
    if (file.info(path)$size > 50 * 1024^2) stop("Le fichier dépasse 50 Mo.")
    if (!(sep %in% c(";", ",", "\t")) || !(dec %in% c(".", ",")) || identical(sep, dec))
      stop("Choisissez un séparateur distinct du caractère décimal.")
    d <- utils::read.table(path, header = TRUE, sep = sep, dec = dec, quote = "\"",
      comment.char = "", check.names = FALSE, stringsAsFactors = FALSE,
      na.strings = c("", "NA"), fileEncoding = "UTF-8-BOM", fill = FALSE,
      row.names = NULL)
    vd <- .sp_valider_donnees(d)
    d <- vd$data
    metadata <- list(origin = "import", filename = basename(path),
      n = nrow(d), p = ncol(d), data_id = empreinte_donnees_simpath(d),
      missing_count = sum(is.na(d)), missing_by_variable = as.list(colSums(is.na(d))),
      duplicate_rows = sum(duplicated(d)), column_mapping = vd$mapping,
      imported_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      provenance = "Données fournies par l'utilisateur; leur origine et leur plan de collecte doivent être documentés.")
    changements <- vd$mapping$nom_original != vd$mapping$nom_modele
    msg <- paste(nrow(d), "observations et", ncol(d), "variables importées.")
    if (any(changements)) msg <- paste(msg, "Noms adaptés pour le modèle :",
      paste(paste(vd$mapping$nom_original[changements], "→", vd$mapping$nom_modele[changements]), collapse = "; "))
    if (anyNA(d)) msg <- paste(msg, sum(is.na(d)), "valeurs manquantes : choisissez et justifiez leur traitement.")
    if (metadata$duplicate_rows > 0) msg <- paste(msg, metadata$duplicate_rows,
      "lignes identiques repérées et conservées; vérifiez leur provenance.")
    list(ok = TRUE, message = msg, data = d, metadata = metadata)
  }, error = function(e) list(ok = FALSE, message = conditionMessage(e), data = NULL, metadata = NULL))
}

.sp_frame <- function(x, cols) {
  if (is.null(x) || !length(x))
    return(as.data.frame(setNames(rep(list(character()), length(cols)), cols), stringsAsFactors = FALSE))
  d <- if (is.data.frame(x)) x else as.data.frame(x, stringsAsFactors = FALSE)
  if (!all(cols %in% names(d))) stop("Spécification du modèle incomplète.", call. = FALSE)
  d <- d[, cols, drop = FALSE]
  d[] <- lapply(d, as.character); rownames(d) <- NULL
  d
}

.sp_valider_modele <- function(m, noms) {
  vars <- as.character(unlist(.sp_default(m$variables, noms), use.names = FALSE))
  if (length(vars) < 2L || anyDuplicated(vars) || !all(vars %in% noms))
    stop("Les variables du modèle ne correspondent pas aux données.", call. = FALSE)
  edges <- .sp_frame(m$edges, c("de", "vers"))
  covs <- .sp_frame(m$covs, c("a", "b"))
  if (anyNA(edges) || anyNA(covs) || !all(unlist(edges, use.names = FALSE) %in% vars) ||
      !all(unlist(covs, use.names = FALSE) %in% vars))
    stop("Une flèche ou covariance désigne une variable absente.", call. = FALSE)
  if (any(edges$de == edges$vers) || any(covs$a == covs$b) || anyDuplicated(edges))
    stop("Flèche ou covariance répétée ou dirigée vers elle-même.", call. = FALSE)
  if (nrow(covs)) {
    keys <- vapply(seq_len(nrow(covs)), function(i) paste(sort(c(covs$a[i], covs$b[i])), collapse = "|"), "")
    if (anyDuplicated(keys) || !all(unlist(covs, use.names = FALSE) %in% edges$vers))
      stop("Les covariances résiduelles doivent relier deux variables endogènes distinctes.", call. = FALSE)
  }
  # Tri topologique : le périmètre exclut les cycles dirigés.
  reste <- vars
  while (length(reste)) {
    entree <- reste[!reste %in% edges$vers[edges$de %in% reste]]
    if (!length(entree)) stop("Le projet contient une boucle; simPath traite les modèles sans cycle dirigé.", call. = FALSE)
    reste <- setdiff(reste, entree)
  }
  list(edges = edges, covs = covs, variables = vars)
}

.sp_options <- function(x) {
  est <- as.character(.sp_default(x$estimator, "ML"))
  mis <- as.character(.sp_default(x$missing, "listwise"))
  if (length(est) != 1L || !est %in% c("ML", "MLR") ||
      length(mis) != 1L || !mis %in% c("listwise", "fiml"))
    stop("Estimateur ou traitement des manquants non pris en charge.", call. = FALSE)
  list(estimator = est, missing = mis, fixed.x = FALSE,
       meanstructure = TRUE, auto.cov.y = FALSE)
}

.sp_json <- function(x, path) {
  .sp_pkg("jsonlite")
  jsonlite::write_json(x, path, auto_unbox = TRUE, dataframe = "rows", pretty = TRUE,
                      digits = NA, na = "null", null = "null")
}
.sp_csv_exact <- function(d, path) {
  z <- lapply(d, function(x) if (is.numeric(x)) {
    out <- format(x, digits = 17, scientific = TRUE, trim = TRUE)
    out[is.na(x)] <- NA_character_; out
  } else as.character(x))
  z <- as.data.frame(z, check.names = FALSE, stringsAsFactors = FALSE)
  names(z) <- names(d)
  utils::write.table(z, path, sep = ",", dec = ".", row.names = FALSE,
                     col.names = TRUE, quote = which(!vapply(d, is.numeric, logical(1))),
                     na = "NA", fileEncoding = "UTF-8")
}
.sp_lire_csv_exact <- function(path) {
  d <- utils::read.csv(path, check.names = FALSE, colClasses = "numeric",
                      na.strings = "NA", fileEncoding = "UTF-8", numerals = "no.loss")
  .sp_valider_donnees(d, renommer = FALSE)$data
}
.sp_sans_objets <- function(x) {
  if (is.null(x) || is.atomic(x)) return(x)
  if (is.data.frame(x)) return(x)
  if (isS4(x) || is.environment(x) || is.function(x) || is.language(x)) return(NULL)
  if (is.list(x)) return(lapply(x, .sp_sans_objets))
  NULL
}

exporter_dossier_simpath <- function(file, analyse) {
  .sp_pkg("jsonlite"); .sp_pkg("zip"); .sp_pkg("digest")
  d <- .sp_valider_donnees(analyse$data, renommer = FALSE)$data
  m <- .sp_valider_modele(analyse$model, names(d))
  op <- .sp_options(.sp_default(analyse$options, list()))
  dest <- file.path(normalizePath(dirname(file), mustWork = TRUE), basename(file))
  tmp <- tempfile("simpath-export-"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  dir.create(file.path(tmp, "resultats")); dir.create(file.path(tmp, "moteur"))
  meta <- .sp_default(analyse$data_meta, list())
  meta$data_id <- empreinte_donnees_simpath(d); meta$n <- nrow(d); meta$p <- ncol(d)
  meta$missing_count <- sum(is.na(d))
  sc <- .sp_default(analyse$scenario, list())
  scenario <- sc[intersect(names(sc), c("titre", "histoire", "vars", "source", "id"))]
  eff <- analyse$effects
  boot <- if (!is.null(eff)) attr(eff, "bootstrap") else NULL
  rp <- analyse$replications
  rep_spec <- if (!is.null(rp)) list(scenario_id = rp$scenario_id,
    n = rp$n, R = rp$R, seed = .sp_default(rp$seed, rp$options$seed),
    estimator = .sp_default(rp$options$estimator, "ML"),
    alpha = .sp_default(rp$options$alpha, .05), inference = .sp_default(rp$options$inference, TRUE)) else NULL
  versions <- setNames(lapply(c("lavaan", "shiny", "bslib", "jsonlite", "digest", "zip"),
    function(p) if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else NA_character_),
    c("lavaan", "shiny", "bslib", "jsonlite", "digest", "zip"))
  app_version <- if (exists("SIMPATH_VERSION", inherits = TRUE)) get("SIMPATH_VERSION", inherits = TRUE) else "2.0.0"
  manifest <- list(schema = SIMPATH_PROJECT_SCHEMA, application = "simPath",
    application_version = app_version, created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    data = meta, scenario = scenario, options = op, bootstrap = boot, replications = rep_spec,
    R_version = R.version.string, package_versions = versions,
    standardization = "b : unités originales; beta : std.all, variances impliquées par le modèle.",
    notes = "Les modèles mémorisés et le journal peuvent concerner d'autres échantillons; leurs identifiants sont conservés. Aucun test entre échantillons différents n'est autorisé.")
  .sp_csv_exact(d, file.path(tmp, "donnees.csv"))
  .sp_json(manifest, file.path(tmp, "projet.json"))
  .sp_json(m, file.path(tmp, "modele.json"))
  if (!is.null(analyse$journal)) .sp_json(.sp_sans_objets(analyse$journal), file.path(tmp, "journal.json"))
  if (!is.null(analyse$decisions)) .sp_json(.sp_sans_objets(analyse$decisions), file.path(tmp, "decisions.json"))
  if (!is.null(analyse$memo)) .sp_json(.sp_sans_objets(analyse$memo), file.path(tmp, "modeles_memorises.json"))
  if (!is.null(analyse$comparaison))
    .sp_json(.sp_sans_objets(analyse$comparaison), file.path(tmp, "resultats/comparaison.json"))
  if (!is.null(analyse$replications)) {
    .sp_json(.sp_sans_objets(analyse$replications), file.path(tmp, "resultats/replications.json"))
    for (nm in c("summary", "parameter_summary", "indirect_summary", "failure_log")) {
      tab <- analyse$replications[[nm]]
      if (is.data.frame(tab) && ncol(tab))
        .sp_csv_exact(tab, file.path(tmp, paste0("resultats/replications_", nm, ".csv")))
    }
  }
  res <- analyse$fit
  if (!is.null(res) && isTRUE(res$ok)) {
    if (is.data.frame(res$pe)) .sp_csv_exact(res$pe, file.path(tmp, "resultats/parametres.csv"))
    if (!is.null(res$fm)) .sp_csv_exact(data.frame(indice = names(res$fm), valeur = as.numeric(res$fm)),
                                       file.path(tmp, "resultats/ajustement.csv"))
    .sp_json(.sp_sans_objets(res[intersect(names(res),
      c("ok", "n", "n_input", "missing_count", "sample_status", "non_ident", "admissible",
        "diagnostics", "warnings", "avert", "options", "syntaxe"))]), file.path(tmp, "resultats/diagnostics.json"))
  }
  if (is.data.frame(eff)) {
    .sp_csv_exact(eff, file.path(tmp, "resultats/effets.csv"))
    .sp_json(.sp_sans_objets(attributes(eff)[setdiff(names(attributes(eff)), c("names", "row.names", "class"))]),
             file.path(tmp, "resultats/effets_metadata.json"))
  }
  writeLines(capture.output(utils::sessionInfo()), file.path(tmp, "sessionInfo.txt"), useBytes = TRUE)
  moteur <- c("global.R", "recherche.R")
  if (!all(file.exists(moteur)))
    stop("L'export doit être lancé depuis le répertoire de l'application (global.R et recherche.R).", call. = FALSE)
  if (!all(file.copy(moteur, file.path(tmp, "moteur"), overwrite = TRUE)))
    stop("Impossible de joindre le moteur au dossier.", call. = FALSE)
  manifest$engine_sha256 <- as.list(setNames(vapply(moteur, function(p)
    digest::digest(file = file.path(tmp, "moteur", p), algo = "sha256"), ""), moteur))
  .sp_json(manifest, file.path(tmp, "projet.json"))
  writeLines(c(
    "# simPath : reproduction d'un dossier exporté. Ne lance pas l'interface.",
    "# Usage : Rscript rejouer.R [repertoire_du_dossier]",
    "# Dépendances : shiny, bslib, lavaan, ggplot2, DT, MASS, jsonlite, digest, zip.",
    "args <- commandArgs(trailingOnly=TRUE)",
    "f <- grep('^--file=', commandArgs(), value=TRUE)",
    "base <- if (length(args)) args[[1]] else if (length(f)) dirname(sub('^--file=', '', f[[1]])) else '.'",
    "base <- normalizePath(base, mustWork=TRUE)",
    "source(file.path(base, 'moteur', 'global.R'), encoding='UTF-8')",
    "source(file.path(base, 'moteur', 'recherche.R'), encoding='UTF-8')",
    "p <- importer_projet_simpath(base)",
    "if (!isTRUE(p$ok)) stop(p$message)",
    "a <- p$analyse; m <- a$model; o <- a$options",
    "r <- ajuster_chemins(a$data, m$edges, m$variables, covs=m$covs, mi_cov=TRUE, estimator=o$estimator, missing=o$missing)",
    "if (!isTRUE(r$ok)) stop(r$msg)",
    "out <- file.path(base, 'rejeu'); dir.create(out, showWarnings=FALSE)",
    ".sp_csv_exact(r$pe, file.path(out, 'parametres.csv'))",
    ".sp_csv_exact(data.frame(indice=names(r$fm), valeur=as.numeric(r$fm)), file.path(out, 'ajustement.csv'))",
    "ref <- file.path(base, 'resultats', 'parametres.csv')",
    "if (file.exists(ref)) {",
    "  ancien <- read.csv(ref, check.names=FALSE)",
    "  k <- intersect(c('est','se','std.all'), names(r$pe))",
    "  comparaison <- all.equal(ancien[,k,drop=FALSE], r$pe[,k,drop=FALSE], tolerance=1e-7, check.attributes=FALSE)",
    "  print(comparaison)",
    "  writeLines(capture.output(print(comparaison)), file.path(out, 'comparaison-parametres.txt'))",
    "  if (!isTRUE(comparaison)) warning('Les coefficients diffèrent : examiner comparaison-parametres.txt et les versions.')",
    "}",
    "b <- a$bootstrap",
    "if (!is.null(b) && !is.null(b$seed) && !is.null(b$requested)) {",
    "  e <- decomposer_effets(a$data[,m$variables,drop=FALSE], m$edges, B_boot=b$requested, graine=b$seed, covs=m$covs, estimator=o$estimator, missing=o$missing)",
    "  .sp_csv_exact(e, file.path(out, 'effets.csv'))",
    "  print(attr(e, 'bootstrap'))",
    "}",
    "s <- a$replications",
    "if (!is.null(s) && !is.null(s$scenario_id) && s$scenario_id %in% names(SCENARIOS)) {",
    "  q <- repliquer(s$scenario_id, m$edges, m$variables, n=s$n, R=s$R, graine=s$seed, covs_u=m$covs, estimator=s$estimator, alpha=s$alpha, inference=s$inference)",
    "  for (nm in c('summary', 'parameter_summary', 'indirect_summary', 'failure_log')) {",
    "    if (is.data.frame(q[[nm]]) && ncol(q[[nm]])) .sp_csv_exact(q[[nm]], file.path(out, paste0('replications_',nm,'.csv')))",
    "  }",
    "}",
    "writeLines(capture.output(sessionInfo()), file.path(out,'sessionInfo.txt'))",
    "cat('Rejeu terminé. Examiner les diagnostics et les écarts éventuels de versions.\n')"
  ), file.path(tmp, "rejouer.R"), useBytes = TRUE)
  writeLines(c(
    "DOSSIER REPRODUCTIBLE SIMPATH",
    "",
    "donnees.csv contient les valeurs exactes, avec NA pour les manquants.",
    "projet.json contient origine, options, versions et identifiant de contenu.",
    "modele.json décrit les variables, flèches et covariances résiduelles.",
    "resultats/ contient les sorties de l'analyse courante qui ont été calculées.",
    "decisions.json et journal.json conservent les décisions et l'historique disponibles.",
    "modeles_memorises.json est un inventaire; vérifier données et options avant toute comparaison.",
    "",
    "REFAIRE L'ANALYSE",
    "Extraire le ZIP. Dans R, installer les dépendances listées au début de rejouer.R.",
    "Depuis un terminal : Rscript rejouer.R",
    "Le script utilise le moteur joint et écrit dans le sous-dossier rejeu.",
    "Comparer versions, avertissements, nombres d'observations et résultats.",
    "Le bootstrap est rejoué seulement si ses paramètres ont été conservés.",
    "Les réplications sont rejouées si leur générateur et leurs réglages sont archivés.",
    "",
    "REPRENDRE DANS SIMPATH",
    "Dans Construire et évaluer, ouvrir Restaurer un dossier (ZIP), choisir le fichier puis Restaurer le dossier.",
    "L'application lit JSON et CSV et recalcule le modèle; elle n'exécute aucun script importé.",
    "Le projet retrouve les données, le modèle, les options et les décisions.",
    "Les résultats et mémoires antérieurs sont des archives, pas des calculs courants.",
    "",
    "PORTÉE",
    "Modèles linéaires sans cycle dirigé sur variables observées numériques, individus indépendants.",
    "Justifier les conditions de ML/MLR et des manquants; FIML n'établit pas à lui seul MAR.",
    "Les données issues de matrices publiées restent des reconstructions synthétiques.",
    "Le dossier peut contenir vos données individuelles : choisir les destinataires en conséquence."
  ), file.path(tmp, "LIRE_D_ABORD.txt"), useBytes = TRUE)
  zip::zipr(dest, files = list.files(tmp, all.files = FALSE), root = tmp, recurse = TRUE)
  invisible(dest)
}

importer_projet_simpath <- function(path) {
  tryCatch({
    .sp_pkg("jsonlite"); .sp_pkg("digest")
    wanted <- c("projet.json", "modele.json", "donnees.csv", "decisions.json", "journal.json")
    temp <- NULL
    if (dir.exists(path)) {
      base <- normalizePath(path, mustWork = TRUE)
    } else {
      if (!file.exists(path) || file.info(path)$size > 100 * 1024^2) stop("Archive introuvable ou supérieure à 100 Mo.")
      z <- utils::unzip(path, list = TRUE)
      if (anyDuplicated(z$Name)) stop("L'archive contient des noms de fichiers répétés.")
      if (!all(wanted[1:3] %in% z$Name)) stop("Le ZIP ne contient pas un projet simPath complet.")
      limites <- z$Length[z$Name %in% wanted]
      if (any(!is.finite(limites)) || sum(limites) > 120 * 1024^2) stop("Le contenu du projet dépasse la limite de taille.")
      if (any(z$Length[z$Name %in% c("projet.json", "modele.json", "decisions.json", "journal.json")] > 5 * 1024^2))
        stop("Un document JSON du projet est trop volumineux.")
      temp <- tempfile("simpath-import-"); dir.create(temp)
      on.exit(unlink(temp, recursive = TRUE), add = TRUE)
      utils::unzip(path, files = intersect(wanted, z$Name), exdir = temp)
      base <- temp
    }
    if (!all(file.exists(file.path(base, wanted[1:3])))) stop("Projet incomplet.")
    p <- jsonlite::fromJSON(file.path(base, "projet.json"), simplifyDataFrame = TRUE)
    if (!identical(p$application, "simPath") || length(p$schema) != 1L ||
        !isTRUE(p$schema == SIMPATH_PROJECT_SCHEMA)) stop("Version de projet non prise en charge.")
    d <- .sp_lire_csv_exact(file.path(base, "donnees.csv"))
    id <- empreinte_donnees_simpath(d)
    if (length(p$data$data_id) != 1L || !identical(p$data$data_id, id))
      stop("Les données ne correspondent plus à l'empreinte enregistrée dans le projet.")
    m <- .sp_valider_modele(jsonlite::fromJSON(file.path(base, "modele.json")), names(d))
    op <- .sp_options(p$options)
    lire <- function(nom) if (file.exists(file.path(base, nom))) jsonlite::fromJSON(file.path(base, nom)) else NULL
    analyse <- list(data = d, data_meta = p$data, model = m, options = op,
      scenario = p$scenario, decisions = lire("decisions.json"), journal = lire("journal.json"),
      bootstrap = p$bootstrap, replications = p$replications, archive_versions = p$package_versions)
    list(ok = TRUE, message = "Projet chargé. Données et modèle vérifiés; les résultats doivent être recalculés avec la version courante.",
         analyse = analyse)
  }, error = function(e) list(ok = FALSE, message = conditionMessage(e), analyse = NULL))
}
