# Régressions fonctionnelles de simPath. À lancer depuis la racine de l'application.
# Les assertions testent des contrats de provenance et de conservation, sans navigateur.
stopifnot(file.exists("app.R"), requireNamespace("shiny", quietly = TRUE))
app_env <- new.env(parent = globalenv())
sys.source("app.R", envir = app_env, keep.source = FALSE)
cat("Environnement :", R.version.string, "| lavaan", as.character(utils::packageVersion("lavaan")), "\n")
assert <- function(ok, message) if (!isTRUE(ok)) stop(message, call. = FALSE)

# Une mise à jour à capacité pleine ne doit supprimer aucune autre mémoire.
mem <- setNames(lapply(1:5, function(i) list(version = i)), LETTERS[1:5])
updated <- app_env$memoriser_workflow(mem, "C", list(version = 99))
assert(identical(names(updated), LETTERS[1:5]), "Remplacer C a supprimé une autre mémoire.")
assert(identical(updated$A, mem$A) && identical(updated$C$version, 99), "Le remplacement n'a pas conservé A et mis à jour C.")
added <- app_env$memoriser_workflow(updated, "F", list(version = 6))
assert(identical(names(added), LETTERS[2:6]), "L'éviction à l'ajout n'est pas celle annoncée.")
cat("PASS mémoire : remplacement sans perte et ajout à capacité pleine\n")

# Test serveur : la graine saisie ne peut être attribuée à des données non régénérées.
shiny::testServer(app_env$server, {
  session$setInputs(origine = "simulation", scen = "reussite", n = 400, graine = 2026,
    estimateur = "ML", manquants = "listwise", mesurees = SCENARIOS$reussite$vars$nom,
    avance = FALSE, aff = "std", aff_err = TRUE, aff_r2 = TRUE,
    nboot = 200, graine_boot = 2026, graine_rep = 2026, rep_n = 400, rep_R = "100")
  session$flushReact()
  initial <- donnees(); initial_id <- cle_donnees(); initial_meta <- donnees_appliquees()$meta
  assert(nrow(initial) == 400 && initial_meta$seed == 2026, "Initialisation des données incorrecte.")
  assert(isTRUE(res()$ok), paste("Estimation initiale invalide :", res()$msg))
  session$setInputs(graine = 7)
  assert(identical(donnees(), initial), "La saisie a modifié les données avant application.")
  assert(donnees_appliquees()$meta$seed == 2026 && identical(cle_donnees(), initial_id),
         "Une graine non appliquée a changé la provenance des données.")
  session$setInputs(regen = 1)
  applied7 <- donnees(); applied_id <- cle_donnees()
  assert(donnees_appliquees()$meta$seed == 7 && !identical(applied_id, initial_id), "L'application de la graine n'a pas changé le bon échantillon.")
  assert(identical(applied7, simuler_donnees("reussite", 400, 7)), "La graine annoncée ne reproduit pas les données.")
  session$setInputs(regen = 2)
  assert(identical(donnees(), applied7) && identical(cle_donnees(), applied_id), "La reproduction du même échantillon a changé son identité.")
  cat("PASS serveur : graine appliquée, données et reproduction cohérentes\n")

  # Le nouveau tirage conserve une graine réutilisable, même avant retour du client.
  session$setInputs(nouveau_tirage = 1)
  generated <- donnees_appliquees()
  assert(generated$meta$seed != 7 && !identical(generated$meta$data_id, applied_id), "Le nouveau tirage a conservé l'ancien échantillon.")
  assert(identical(generated$data, simuler_donnees("reussite", 400, generated$meta$seed)), "Le nouveau tirage n'est pas reproductible.")
  # testServer ne réémet pas les updateNumericInput du client : simuler ce retour.
  session$setInputs(graine = generated$meta$seed)
  cat("PASS serveur : nouveau tirage et graine reconstructible\n")

  # Trois réplications suffisent à contrôler le raccordement et la provenance,
  # sans prétendre valider une estimation de puissance avec ce nombre minime.
  session$setInputs(rep_n = 100, rep_R = "3", go_rep = 1)
  rp <- repl_valide()
  assert(rp$diagnostics$attempted == 3 && nrow(rp$parameter_summary) > 0,
         "Les synthèses du moteur de réplications ne parviennent pas au serveur.")
  assert(!is.null(rp$options$alpha) && isTRUE(rp$options$inference), "Les options du moteur ont été écrasées.")
  assert(!is.null(analyse_export()$replications), "La simulation courante est absente du dossier.")
  session$setInputs(graine_rep = 3000)
  assert(!app_env$resultat_courant_workflow(repl_observe(), signature_rep()) && is.null(analyse_export()$replications),
         "Une simulation calculée avec une autre graine reste dans le dossier courant.")
  cat("PASS serveur : réplications raccordées et invalidation des réglages\n")

  session$setInputs(go_eff = 1)
  e <- eff_valide()
  assert(isTRUE(attr(e, "diagnostics")$valid) && app_env$resultat_courant_workflow(e, signature_eff()), "Le calcul d'effets n'est pas associé à l'analyse courante.")
  assert(isTRUE(ctx_mission()$effects_current), "Les missions ne reconnaissent pas les effets actuels.")
  assert(!is.null(analyse_export()$effects), "Le résultat bootstrap valide a été perdu dans l'export.")
  session$setInputs(n = 800)
  assert(nrow(donnees()) == 400, "Le N saisi a été appliqué sans commande explicite.")
  session$setInputs(regen = 3)
  assert(nrow(donnees()) == 800, "Le N appliqué n'a pas actualisé les données.")
  assert(!app_env$resultat_courant_workflow(eff_observe(), signature_eff()), "L'ancien bootstrap est encore considéré courant.")
  assert(is.null(analyse_export()$effects), "Un bootstrap périmé entre dans le dossier reproductible.")
  assert(!isTRUE(ctx_mission()$effects_current), "Un calcul ancien valide encore une mission de calcul.")
  html <- as.character(rapport_html())
  assert(!grepl("Intervalles bootstrap percentile :", html, fixed = TRUE), "Le rapport contient encore les anciens intervalles.")
  cat("PASS serveur : ancien bootstrap exclu du rapport et du dossier après changement de N\n")

  session$setInputs(nom_mod = "A", memo = 1)
  session$setInputs(n = 400, regen = 4)
  session$setInputs(nom_mod = "B", memo = 2, cmp1 = "A", cmp2 = "B")
  assert(!memoires_comparables(), "Les mémoires sur différents échantillons sont déclarées comparables.")
  assert(identical(comparaison_courante()$type, "incomparable"), "Le moteur autorise une comparaison entre échantillons.")
  assert(grepl("Attention : ces mémoires", as.character(rapport_html()), fixed = TRUE), "Le rapport perd l'avertissement de non-comparabilité.")
  cat("PASS serveur : comparabilité conservée dans le rapport\n")

  # Export et restauration conservent données, modèle, options et décisions.
  session$setInputs(decision_note = "Hypothèse annoncée avant comparaison.", consigner_decision = 1)
  a <- analyse_export(); file <- tempfile(fileext = ".zip")
  exporter_dossier_simpath(file, a)
  restored <- importer_projet_simpath(file)
  assert(isTRUE(restored$ok), paste("Restauration du dossier impossible :", restored$message))
  assert(identical(empreinte_donnees_simpath(restored$analyse$data), cle_donnees()), "Les données exportées et restaurées diffèrent.")
  assert(meme_modele(restored$analyse$model$edges, edges_eff(), restored$analyse$model$covs, covs_eff()), "Le modèle restauré diffère.")
  assert(identical(restored$analyse$options$estimator, options_estimation()$estimator), "L'estimateur est perdu à la restauration.")
  assert(nrow(restored$analyse$decisions) == 1 && identical(restored$analyse$decisions$decision[1], decisions()$decision[1]), "Le journal des décisions est perdu.")
  # Vérifier aussi la voie serveur de restauration, avec retour de l'input client.
  session$setInputs(projet_zip = list(datapath = file, name = "test.zip"), restaurer_projet = 1)
  session$setInputs(origine = "import", mesurees = names(restored$analyse$data))
  session$flushReact()
  assert(import_mode() && identical(cle_donnees(), empreinte_donnees_simpath(restored$analyse$data)), "Le serveur n'a pas appliqué les données restaurées.")
  assert(meme_modele(edges_eff(), a$model$edges, covs_eff(), a$model$covs), "Le serveur a remplacé le modèle restauré.")
  assert(nrow(decisions()) == 1 && length(memo()) == 0, "Restauration incorrecte du journal ou des mémoires.")
  unlink(file)
  cat("PASS serveur : export/restauration du dossier et des décisions\n")

  # La voie CSV conserve les NA et applique les options MLR/FIML explicites.
  d_na <- initial
  d_na[1:12, 1] <- NA_real_
  d_na[13:24, ncol(d_na)] <- NA_real_
  csv <- tempfile(fileext = ".csv")
  utils::write.csv2(d_na, csv, row.names = FALSE, na = "")
  session$setInputs(csv_donnees = list(datapath = csv, name = "donnees_test.csv"), csv_sep = ";", csv_dec = ",",
                    appliquer_import = 1, estimateur = "MLR", manquants = "fiml", mesurees = names(d_na))
  set_edges(SCENARIOS$reussite$depart, "Hypothèse importée", COV_VIDE)
  session$flushReact()
  assert(import_mode() && anyNA(donnees()), "Le CSV n'a pas conservé les valeurs manquantes.")
  fit_na <- res()
  assert(isTRUE(fit_na$ok) && fit_na$n == nrow(d_na) && identical(fit_na$options$estimator, "MLR"),
         paste("L'analyse MLR/FIML importée a échoué :", fit_na$msg))
  assert(grepl("paires disponibles", as.character(rapport_html()), fixed = TRUE),
         "Le rapport ne distingue pas descriptifs disponibles et estimation FIML.")
  assert(is.null(analyse_export()$effects) && is.null(analyse_export()$replications),
         "Des résultats de scénario ont été repris avec les données importées.")
  unlink(csv)
  cat("PASS serveur : import CSV, MLR/FIML et exclusion des résultats antérieurs\n")

  # Un retour en arrière restaure les covariances supprimées par le mode simple.
  session$setInputs(avance = TRUE)
  endo <- unique(edges_eff()$vers)
  cv <- data.frame(a = endo[1], b = endo[2], stringsAsFactors = FALSE)
  set_edges(edges(), "Covariance pour contrôler l'annulation", cv)
  session$setInputs(avance = FALSE)
  assert(nrow(covs()) == 0 && isTRUE(tail(pile(), 1)[[1]]$avance),
         "La désactivation n'a pas conservé l'état avancé dans l'annulation.")
  session$setInputs(annuler = 1)
  assert(identical(cle_cov(covs()), cle_cov(cv)), "Annuler n'a pas restauré les covariances.")
  # Le retour de updateCheckboxInput est ici simulé; son rendu relève du navigateur.
  session$setInputs(avance = TRUE)
  assert(nrow(covs()) == 1, "Le retour au mode avancé efface la covariance restaurée.")
  cat("PASS serveur : conservation du modèle et de l'état avancé à l'annulation\n")
})

# Le rapport exporte aussi les covariances résiduelles dans leurs unités.
shiny::testServer(app_env$server, {
  session$setInputs(origine = "simulation", scen = "bienetre", n = 400, graine = 2026,
    estimateur = "ML", manquants = "listwise", mesurees = SCENARIOS$bienetre$vars$nom,
    avance = TRUE, aff = "std", aff_err = TRUE, aff_r2 = TRUE,
    nboot = 200, graine_boot = 2026, graine_rep = 2026, rep_n = 400, rep_R = "100")
  set_edges(SCENARIOS$bienetre$vrai[, c("de", "vers")], "Modèle avec covariance résiduelle", vrai_cov(SCENARIOS$bienetre))
  session$flushReact()
  assert(isTRUE(res()$ok), "Le modèle de contrôle des covariances résiduelles est invalide.")
  html <- as.character(rapport_html())
  assert(grepl("covariance résiduelle dans les unités originales", html, fixed = TRUE),
         "Le rapport n'explicite pas l'échelle des covariances résiduelles.")
  assert(grepl("IC 95 % de b", html, fixed = TRUE), "Le rapport n'affiche pas les intervalles des coefficients.")
  cat("PASS serveur : rapport avec covariance résiduelle et incertitude\n")
})
cat("Tests workflow terminés. Ils ne remplacent pas une recette de navigateur.\n")
