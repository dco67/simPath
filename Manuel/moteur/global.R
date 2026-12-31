# =============================================================================
#  simPath — global.R : moteur de l'application
#  Analyse des chemins (path analysis) sur variables OBSERVÉES, modèles
#  récursifs (sans boucle). Estimation : lavaan (ML), en arrière-plan.
# =============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(lavaan)
  library(ggplot2)
  library(DT)
})

COUL <- c(bleu = "#2c7fb8", orange = "#d95f02", vert = "#1b9e77",
          rouge = "#c0392b", gris = "#8a949c", fonce = "#173d61")

# Matrice symétrique à partir de son triangle inférieur (diagonale comprise), lu ligne par ligne
mat_basse <- function(x, names) {
  p <- length(names); m <- matrix(0, p, p, dimnames = list(names, names))
  m[upper.tri(m, diag = TRUE)] <- x; m[lower.tri(m)] <- t(m)[lower.tri(m)]; m
}

# ── Scénarios ────────────────────────────────────────────────────────────
# Chaque scénario : variables (nom court = nom de colonne, libellé, position
# dans le diagramme), corrélations entre variables exogènes, et VRAI modèle
# (coefficients standardisés) qui sert à générer les données.
# Les positions (x, y) sont exprimées dans un repère 1000 × 460.
SCENARIOS <- list(
  reussite = list(
    titre = "Réussite scolaire",
    histoire = paste(
      "Une enquête auprès d'élèves du secondaire mesure le statut",
      "socio-économique de la famille (SSE), le soutien parental perçu, la",
      "motivation scolaire, l'effort (heures d'étude) et la réussite (moyenne",
      "générale). La question : par quels chemins le milieu familial est-il",
      "relié à la réussite ?"),
    vars = data.frame(
      nom = c("SSE", "Soutien", "Motivation", "Effort", "Reussite"),
      libelle = c("Statut socio-économique", "Soutien parental", "Motivation",
                  "Effort", "Réussite"),
      x = c(110, 110, 420, 680, 900), y = c(100, 360, 265, 110, 330),
      moy = c(50, 3.5, 3.2, 12, 72), et = c(10, .8, .7, 4, 9),
      stringsAsFactors = FALSE),
    cor_exo = list(c("SSE", "Soutien", .30)),
    vrai = data.frame(
      de   = c("Soutien", "SSE", "Motivation", "Effort", "Motivation", "SSE"),
      vers = c("Motivation", "Motivation", "Effort", "Reussite", "Reussite", "Reussite"),
      beta = c(.45, .15, .50, .40, .15, .25), stringsAsFactors = FALSE),
    depart = data.frame(de = c("SSE", "Soutien", "Motivation", "Effort"),
                        vers = c("Motivation", "Motivation", "Effort", "Reussite"),
                        stringsAsFactors = FALSE)),

  plage = list(
    titre = "Glaces et noyades : la cause commune",
    histoire = paste(
      "Sur 365 jours, une ville relève la température maximale, la",
      "fréquentation des plages, les ventes de crème glacée et le nombre",
      "d'interventions de sauvetage. Les ventes de glaces et les sauvetages",
      "sont fortement corrélés. Les glaces provoquent-elles des noyades ?"),
    vars = data.frame(
      nom = c("Temperature", "Plage", "Glaces", "Sauvetages"),
      libelle = c("Température", "Fréquentation des plages", "Ventes de glaces",
                  "Sauvetages"),
      x = c(110, 480, 480, 880), y = c(230, 360, 100, 360),
      # Plage en centaines de visiteurs, Glaces en centaines de dollars :
      # des variances d'ordres de grandeur voisins évitent l'échec de lavaan
      # (« Could not compute standard errors ») sur certaines versions.
      moy = c(22, 15, 8, 4), et = c(6, 6, 2.5, 2),
      stringsAsFactors = FALSE),
    cor_exo = list(),
    vrai = data.frame(
      de   = c("Temperature", "Temperature", "Plage"),
      vers = c("Glaces", "Plage", "Sauvetages"),
      beta = c(.70, .75, .65), stringsAsFactors = FALSE),
    depart = data.frame(de = c("Temperature", "Glaces"), vers = c("Glaces", "Sauvetages"),
                        stringsAsFactors = FALSE)),

  formation = list(
    titre = "Programme de prévention : la médiation",
    histoire = paste(
      "Des employés ont suivi un nombre variable d'heures d'un programme de",
      "prévention des accidents. On mesure ensuite leurs connaissances, leur",
      "attitude envers la sécurité et leur comportement sécuritaire observé.",
      "Le programme agit-il directement sur le comportement, ou seulement",
      "par l'intermédiaire de ce qu'il change chez les employés ?"),
    vars = data.frame(
      nom = c("Heures", "Connaissances", "Attitude", "Comportement"),
      libelle = c("Heures de formation", "Connaissances", "Attitude", "Comportement"),
      x = c(110, 400, 650, 900), y = c(230, 100, 360, 230),
      moy = c(10, 60, 4, 70), et = c(4, 12, .9, 10),
      stringsAsFactors = FALSE),
    cor_exo = list(),
    vrai = data.frame(
      de   = c("Heures", "Connaissances", "Attitude", "Heures"),
      vers = c("Connaissances", "Attitude", "Comportement", "Attitude"),
      beta = c(.60, .45, .55, .20), stringsAsFactors = FALSE),
    depart = data.frame(de = c("Heures", "Connaissances", "Attitude"),
                        vers = c("Connaissances", "Attitude", "Comportement"),
                        stringsAsFactors = FALSE)),

  travail = list(
    titre = "Stress au travail",
    histoire = paste(
      "Des infirmières déclarent leur charge de travail, leur autonomie, leur",
      "stress, leur épuisement et leur intention de quitter l'emploi. On veut",
      "comprendre comment les conditions de travail mènent à l'intention de",
      "quitter."),
    vars = data.frame(
      nom = c("Charge", "Autonomie", "Stress", "Epuisement", "Quitter"),
      libelle = c("Charge de travail", "Autonomie", "Stress", "Épuisement",
                  "Intention de quitter"),
      x = c(110, 110, 420, 680, 900), y = c(100, 360, 265, 110, 330),
      moy = c(3.5, 3, 3.2, 2.8, 2.5), et = c(.8, .9, .7, .9, 1),
      stringsAsFactors = FALSE),
    cor_exo = list(c("Charge", "Autonomie", -.25)),
    vrai = data.frame(
      de   = c("Charge", "Autonomie", "Stress", "Epuisement", "Autonomie"),
      vers = c("Stress", "Stress", "Epuisement", "Quitter", "Quitter"),
      beta = c(.50, -.30, .60, .45, -.20), stringsAsFactors = FALSE),
    depart = data.frame(de = c("Charge", "Autonomie", "Stress", "Epuisement"),
                        vers = c("Stress", "Stress", "Epuisement", "Quitter"),
                        stringsAsFactors = FALSE)),
  bienetre = list(
    titre = "Sommeil et humeur : une cause cachée (mode avancé)",
    histoire = paste(
      "En période d'examens, des étudiants déclarent leur activité physique, la",
      "qualité de leur sommeil, leur humeur et leur capacité de concentration.",
      "L'activité physique semble améliorer le sommeil et l'humeur, qui favorisent",
      "à leur tour la concentration. Mais sommeil et humeur restent liés au-delà",
      "de ce que l'activité physique explique… Activez le mode avancé pour",
      "pouvoir corréler des termes d'erreur."),
    vars = data.frame(
      nom = c("Activite", "Sommeil", "Humeur", "Concentration"),
      libelle = c("Activité physique", "Qualité du sommeil", "Humeur", "Concentration"),
      x = c(130, 470, 470, 850), y = c(230, 110, 350, 230),
      moy = c(3, 6.5, 3.4, 60), et = c(1.5, 1.2, .8, 12),
      stringsAsFactors = FALSE),
    cor_exo = list(),
    vrai = data.frame(
      de   = c("Activite", "Activite", "Sommeil", "Humeur"),
      vers = c("Sommeil", "Humeur", "Concentration", "Concentration"),
      beta = c(.40, .35, .40, .30), stringsAsFactors = FALSE),
    # corrélation entre les termes d'erreur : une cause commune non mesurée
    # (le stress des examens) agit sur le sommeil et sur l'humeur
    cov_err = data.frame(a = "Sommeil", b = "Humeur", r = .45, stringsAsFactors = FALSE),
    depart = data.frame(de = c("Activite", "Activite", "Sommeil", "Humeur"),
                        vers = c("Sommeil", "Humeur", "Concentration", "Concentration"),
                        stringsAsFactors = FALSE)),

  # ── Études publiées : les données reproduisent exactement la matrice du livre ──
  syndicat = list(
    titre = "Sentiment syndical (étude publiée)",
    histoire = paste(
      "Étude classique de McDonald et Clelland (1984), reprise par Schumacker et Lomax :",
      "173 ouvriers du textile du sud des États-Unis. Variables : l'âge, l'ancienneté",
      "(années à l'usine), la déférence envers la direction, le soutien au militantisme",
      "ouvrier et le sentiment favorable aux syndicats. Le modèle de l'auteur suppose que l'âge",
      "réduit la déférence et que déférence et âge agissent sur le soutien au militantisme;",
      "déférence, soutien et ancienneté agissent sur le sentiment syndical.",
      "Les observations proposées sont synthétiques et calibrées sur la matrice de covariances publiée.",
      "Les analyses fondées sur ces moments sont comparables sous les mêmes conventions;",
      "les dossiers individuels et leur bootstrap ne sont pas reconstitués. Les moyennes servent à la présentation."),
    publie = list(N = 173,
      source = "McDonald et Clelland (1984), repris par Schumacker et Lomax (A Beginner's Guide to Structural Equation Modeling)",
      S = mat_basse(c(14.610, -5.250, 11.017, -8.057, 11.087, 31.971, -0.482, 0.677, 1.559, 1.021,
                           -18.857, 17.861, 28.250, 7.139, 215.662),
                         names = c("Deference", "Support", "Sentiment", "Years", "Age"))),
    vars = data.frame(
      nom = c("Age", "Years", "Deference", "Support", "Sentiment"),
      libelle = c("Âge", "Ancienneté", "Déférence envers la direction", "Soutien au militantisme",
                  "Sentiment syndical"),
      x = c(130, 130, 430, 500, 880), y = c(370, 85, 380, 205, 130),
      moy = c(45, 10, 15, 15, 20), stringsAsFactors = FALSE),
    depart = data.frame(de = c("Age", "Deference", "Age", "Deference", "Support", "Years"),
                        vers = c("Deference", "Support", "Support", "Sentiment", "Sentiment", "Sentiment"),
                        stringsAsFactors = FALSE)),

  keith = list(
    titre = "Rendement scolaire (étude publiée)",
    histoire = paste(
      "Exemple de Keith (Multiple Regression and Beyond, chapitre sur l'analyse des chemins) :",
      "1 000 élèves du secondaire. Dans le modèle proposé, le milieu familial influence l'aptitude intellectuelle;",
      "les deux influencent la motivation ; les trois influencent le nombre de cours",
      "théoriques suivis ; et les quatre influencent le rendement scolaire. Le modèle de",
      "l'auteur est saturé : la question n'est pas l'ajustement, mais la taille des effets",
      "directs et indirects. Les observations sont synthétiques et calibrées sur la matrice de",
      "corrélations publiée. Les écarts-types et moyennes utilisés sont les échelles de présentation",
      "de cette application; ils ne sont pas attribués aux données originales du livre.",
      "Les résultats fondés sur les moments sont comparables sous les mêmes conventions; le bootstrap original n'est pas reconstitué."),
    publie = list(N = 1000,
      source = "Keith (Multiple Regression and Beyond), modèle de la figure 12.8",
      S = local({
        R <- mat_basse(c(1, .417, 1, .190, .205, 1, .372, .498, .375, 1, .417, .737, .255, .615, 1),
                            names = c("Famille", "Aptitude", "Motivation", "Cours", "Reussite"))
        D <- diag(c(1, 15, 10, 2, 10)); C <- D %*% R %*% D; dimnames(C) <- dimnames(R); C })),
    vars = data.frame(
      nom = c("Famille", "Aptitude", "Motivation", "Cours", "Reussite"),
      libelle = c("Milieu familial", "Aptitude", "Motivation", "Cours suivis", "Rendement scolaire"),
      x = c(120, 230, 500, 560, 890), y = c(330, 95, 385, 80, 235),
      moy = c(0, 100, 50, 4, 50), stringsAsFactors = FALSE),
    depart = data.frame(de = c("Famille", "Famille", "Aptitude", "Famille", "Aptitude", "Motivation",
                               "Famille", "Aptitude", "Motivation", "Cours"),
                        vers = c("Aptitude", "Motivation", "Motivation", "Cours", "Cours", "Cours",
                                 "Reussite", "Reussite", "Reussite", "Reussite"),
                        stringsAsFactors = FALSE))
)
# Pour une étude publiée, le « vrai modèle » est le modèle de l'auteur estimé sur
# la matrice publiée : ses β standardisés et les corrélations entre exogènes
# servent à la vue « La vérité » et aux réplications.
completer_publie <- function(sc) {
  v <- sc$vars$nom; S <- sc$publie$S[v, v]; sc$publie$S <- S
  sc$vars$et <- sqrt(diag(S))
  e <- sc$depart
  syn <- paste(paste(names(tapply(e$de, e$vers, length)), "~", tapply(e$de, e$vers, function(x) paste(x, collapse = " + "))), collapse = "\n")
  f <- lavaan::sem(syn, sample.cov = S, sample.nobs = sc$publie$N, fixed.x = FALSE, meanstructure = TRUE, sample.mean = rep(0, length(v)))
  st <- lavaan::standardizedSolution(f); st <- st[st$op == "~", ]
  sc$vrai <- data.frame(de = e$de, vers = e$vers,
                        beta = st$est.std[match(paste(e$de, e$vers), paste(st$rhs, st$lhs))], stringsAsFactors = FALSE)
  exo <- setdiff(e$de, e$vers); R <- cov2cor(S); sc$cor_exo <- list()
  if (length(exo) > 1) for (pr in utils::combn(exo, 2, simplify = FALSE))
    sc$cor_exo[[length(sc$cor_exo) + 1]] <- c(pr, R[pr[1], pr[2]])
  sc
}
for (k in names(SCENARIOS)) if (!is.null(SCENARIOS[[k]]$publie)) SCENARIOS[[k]] <- completer_publie(SCENARIOS[[k]])
est_publie <- function(cle) !is.null(SCENARIOS[[cle]]$publie)
COV_VIDE <- data.frame(a = character(0), b = character(0), stringsAsFactors = FALSE)
cle_cov <- function(cv) if (is.null(cv) || !nrow(cv)) character(0) else paste(pmin(cv$a, cv$b), pmax(cv$a, cv$b), sep = "~")
vrai_cov <- function(sc) if (is.null(sc$cov_err)) COV_VIDE else sc$cov_err[, c("a", "b")]

# ── Outils de graphe ─────────────────────────────────────────────────────
# Ordre topologique ; NULL s'il existe une boucle.
ordre_topo <- function(noms, de, vers) {
  ordre <- character(0); reste <- noms
  while (length(reste)) {
    libres <- reste[!reste %in% vers[de %in% reste]]
    if (!length(libres)) return(NULL)
    ordre <- c(ordre, libres); reste <- setdiff(reste, libres)
  }
  ordre
}
cree_boucle <- function(edges, de, vers) {
  if (de == vers) return(TRUE)
  is.null(ordre_topo(union(c(edges$de, edges$vers), c(de, vers)),
                     c(edges$de, de), c(edges$vers, vers)))
}

# ── Génération des données à partir du vrai modèle ───────────────────────
# Matrice de corrélation impliquée par le vrai modèle (variables standardisées) :
# chaque endogène, dans l'ordre topologique, reçoit sa covariance avec les
# variables déjà construites ; sa variance totale vaut 1 (erreur = 1 − R²).
# Matrice de corrélations du vrai modèle : Σ = (I − B)⁻¹ Ψ (I − B)⁻ᵀ, où Ψ
# contient les corrélations entre exogènes et les variances d'erreur, ajustées
# par itération pour que chaque variable ait une variance de 1 (modèle
# standardisé). Les erreurs peuvent être corrélées (cov_err).
cov_vraie <- function(sc) {
  v <- sc$vars$nom; p <- length(v)
  B <- matrix(0, p, p, dimnames = list(v, v))
  for (i in seq_len(nrow(sc$vrai))) B[sc$vrai$vers[i], sc$vrai$de[i]] <- sc$vrai$beta[i]
  endo <- unique(sc$vrai$vers)
  Psi <- diag(p); dimnames(Psi) <- list(v, v)
  for (r in sc$cor_exo) { Psi[r[1], r[2]] <- Psi[r[2], r[1]] <- as.numeric(r[3]) }
  A <- solve(diag(p) - B); ce <- sc$cov_err
  for (it in 1:200) {
    if (!is.null(ce)) for (k in seq_len(nrow(ce)))
      Psi[ce$a[k], ce$b[k]] <- Psi[ce$b[k], ce$a[k]] <- ce$r[k] * sqrt(Psi[ce$a[k], ce$a[k]] * Psi[ce$b[k], ce$b[k]])
    S <- A %*% Psi %*% t(A)
    ecart <- 1 - diag(S)[endo]
    if (max(abs(ecart)) < 1e-12) break
    for (y in endo) Psi[y, y] <- Psi[y, y] + ecart[y]
  }
  dimnames(S) <- list(v, v); S
}
simuler_donnees <- function(cle, n = 400, graine = 2026) {
  sc <- SCENARIOS[[cle]]
  if (!is.null(sc$publie)) {
    # Étude publiée : N imposé ; l'échantillon a EXACTEMENT la matrice publiée
    # (empirical = TRUE). Ce sont des pseudo-observations, pas les données
    # originales : seuls les résultats fondés sur les mêmes moments et options
    # ML sont reproductibles; leur bootstrap ne reconstitue pas celui du livre.
    set.seed(1)
    d <- as.data.frame(MASS::mvrnorm(sc$publie$N, mu = sc$vars$moy, Sigma = sc$publie$S, empirical = TRUE))
    names(d) <- sc$vars$nom
    return(d)
  }
  S <- cov_vraie(sc)
  set.seed(graine)
  Z <- MASS::mvrnorm(n, mu = rep(0, ncol(S)), Sigma = S)
  d <- as.data.frame(Z)
  for (j in seq_len(ncol(d))) {
    vj <- sc$vars[j, ]
    d[[j]] <- vj$moy + vj$et * d[[j]]  # aucune quantification cachée des données
  }
  d
}

# ── Spécification et estimation ──────────────────────────────────────────
# Toutes les variables du scénario font partie du modèle : une variable sans
# flèche est déclarée par sa seule variance, ce qui revient à supposer qu'elle
# n'est corrélée à AUCUNE autre. Oublier une variable n'est donc pas neutre :
# le modèle le paie en ajustement, comme dans un vrai logiciel de SEM.
syntaxe_lavaan <- function(edges, vars_tous = NULL, covs = NULL) {
  lignes <- character(0)
  if (nrow(edges)) {
    eq <- tapply(edges$de, edges$vers, function(x) paste(x, collapse = " + "))
    lignes <- paste(names(eq), "~", eq)
  }
  isoles <- setdiff(vars_tous, c(edges$de, edges$vers))
  c(lignes, if (length(isoles)) paste(isoles, "~~", isoles),
    if (!is.null(covs) && nrow(covs)) paste(covs$a, "~~", covs$b))
}
# Corrélations d'erreurs valides : entre deux variables endogènes du modèle
covs_valides <- function(covs, edges) {
  if (is.null(covs) || !nrow(covs)) return(COV_VIDE)
  endo <- unique(edges$vers); covs[covs$a %in% endo & covs$b %in% endo, , drop = FALSE]
}
# Degrés de liberté (exogènes fixées) : moments − paramètres libres
ddl_modele <- function(edges, vars, covs = NULL) {
  endo <- unique(edges$vers); exo <- setdiff(unique(edges$de), endo)
  iso <- setdiff(vars, c(endo, exo)); p <- length(vars); k <- length(exo)
  p * (p + 1) / 2 - k * (k + 1) / 2 - (nrow(edges) + length(endo) + length(iso) + if (is.null(covs)) 0 else nrow(covs))
}
# Une flèche ET une corrélation d'erreurs entre les deux mêmes variables
paires_arc <- function(edges, covs) {
  if (is.null(covs) || !nrow(covs)) return(character(0))
  k <- cle_cov(covs); ke <- cle_cov(data.frame(a = edges$de, b = edges$vers))
  k[k %in% ke]
}

# ── Contrats scientifiques communs ───────────────────────────────────────
# Une seule convention : b dans les unités d'origine; beta = std.all,
# standardisé par les variances impliquées par le modèle. Les exogènes sont
# aléatoires (fixed.x=FALSE), leurs moments libres; toutes les moyennes sont
# libres. Cette vraisemblance jointe permet FIML sans supprimer implicitement
# les cas dont un prédicteur est manquant.
SIMPATH_ENGINE_VERSION <- "2.0.0"
SIMPATH_VERSION <- SIMPATH_ENGINE_VERSION

empreinte_objet <- function(x) {
  if (requireNamespace("digest", quietly = TRUE)) return(digest::digest(x, algo = "sha256"))
  f <- tempfile(); on.exit(unlink(f), add = TRUE)
  saveRDS(x, f, version = 2); unname(tools::md5sum(f))
}
options_analyse <- function(estimator = "ML", missing = "listwise") {
  estimator <- toupper(estimator)
  if (!estimator %in% c("ML", "MLR")) stop("Estimateur pris en charge : ML ou MLR.")
  missing <- tolower(missing)
  if (missing %in% c("ml", "fiml")) missing <- "fiml"
  if (!missing %in% c("listwise", "fiml")) stop("Données manquantes : listwise ou fiml.")
  list(estimator = estimator, missing = missing, fixed.x = FALSE,
       meanstructure = TRUE, auto.cov.y = FALSE)
}
matrice_admissible <- function(S, tol = 1e-9) {
  if (!is.matrix(S) || !nrow(S) || nrow(S) != ncol(S) || any(!is.finite(S)) ||
      any(diag(S) <= 0)) return(FALSE)
  R <- S / sqrt(outer(diag(S), diag(S)))
  if (max(abs(R - t(R))) > 1e-7) return(FALSE)
  ev <- tryCatch(eigen((R + t(R))/2, symmetric = TRUE, only.values = TRUE)$values,
                 error = function(e) NA_real_)
  all(is.finite(ev)) && min(ev) > tol
}
signature_modele <- function(edges, vars, covs = NULL, options = NULL) {
  list(vars = sort(vars), edges = sort(paste(edges$de, edges$vers, sep = ">")),
       covs = sort(cle_cov(covs)), options = options)
}
verifier_specification <- function(edges, vars, covs = NULL) {
  if (!length(vars) || anyDuplicated(vars)) stop("Les variables doivent être distinctes.")
  if (!all(c("de", "vers") %in% names(edges))) stop("Spécification de flèches incomplète.")
  if (!all(c(edges$de, edges$vers) %in% vars)) stop("Une flèche désigne une variable absente.")
  if (anyDuplicated(paste(edges$de, edges$vers))) stop("Une flèche est répétée.")
  if (is.null(ordre_topo(vars, edges$de, edges$vers))) stop("Les boucles ne sont pas prises en charge.")
  if (!is.null(covs) && nrow(covs)) {
    if (!all(c(covs$a,covs$b) %in% unique(edges$vers)) || any(covs$a == covs$b))
      stop("Les covariances résiduelles doivent relier deux variables endogènes distinctes.")
    if (anyDuplicated(cle_cov(covs))) stop("Une covariance résiduelle est répétée.")
  }
  if (ddl_modele(edges, vars, covs) < 0) stop("Degrés de liberté négatifs : modèle non identifié.")
  invisible(TRUE)
}
statut_echec <- function(msg, status = "invalid", warnings = character()) {
  list(ok = FALSE, msg = msg, non_ident = identical(status, "unidentified"),
       admissible = FALSE, warnings = warnings,
       diagnostic = list(valid = FALSE, status = status, converged = FALSE,
                         identified = FALSE, admissible = FALSE, se_available = FALSE,
                         reasons = msg, warnings = warnings))
}
diagnostiquer_fit <- function(fit, edges, vars, inference = TRUE, warnings = character()) {
  converged <- isTRUE(tryCatch(lavaan::lavInspect(fit, "converged"), error = function(e) FALSE))
  reasons <- character()
  if (!converged) reasons <- c(reasons, "L'estimation n'a pas convergé.")
  pe <- tryCatch(lavaan::parameterEstimates(fit, standardized = TRUE), error = function(e) NULL)
  pt <- tryCatch(lavaan::parTable(fit), error = function(e) NULL)
  identified <- FALSE; rank <- NA_integer_; nfree <- if (is.null(pt)) NA_integer_ else max(c(0L,pt$free))
  delta <- tryCatch(lavaan::lavInspect(fit, "delta"), error = function(e) NULL)
  if (is.list(delta)) delta <- delta[[1]]
  if (!is.null(delta) && is.matrix(delta) && ncol(delta) == nfree && all(is.finite(delta))) {
    norms <- sqrt(colSums(delta^2)); safe <- norms > .Machine$double.eps
    if (all(safe)) {
      values <- svd(sweep(delta,2,norms,"/"), nu=0,nv=0)$d
      rank <- sum(values > max(values)*1e-7)
      identified <- rank == nfree
    }
  }
  if (!identified) reasons <- c(reasons, "Identification locale insuffisante ou non vérifiable (rang de la matrice des dérivées).")
  se_available <- !is.null(pt) && "se" %in% names(pt) &&
    all(is.finite(pt$se[pt$free > 0])) && all(pt$se[pt$free > 0] >= 0)
  if (inference && !se_available) reasons <- c(reasons, "Les erreurs-types des paramètres libres ne sont pas disponibles.")
  Sigma <- tryCatch(lavaan::lavInspect(fit,"cov.ov")[vars,vars,drop=FALSE], error=function(e) NULL)
  B <- matrix(0,length(vars),length(vars),dimnames=list(vars,vars))
  if (!is.null(pe)) {
    pr <- pe[pe$op == "~",]
    if (nrow(pr)) B[cbind(pr$lhs,pr$rhs)] <- pr$est
  }
  Psi <- if (!is.null(Sigma)) (diag(length(vars))-B) %*% Sigma %*% t(diag(length(vars))-B) else NULL
  admissible <- !is.null(pe) && all(is.finite(pe$est)) && matrice_admissible(Sigma) && matrice_admissible(Psi)
  if (!admissible) reasons <- c(reasons,"Solution inadmissible : moments, variances ou covariance résiduelle non valides.")
  post <- isTRUE(tryCatch(suppressWarnings(lavaan::lavInspect(fit,"post.check")),error=function(e) FALSE))
  admissible <- admissible && post
  if (!post && !any(grepl("inadmissible",reasons))) reasons <- c(reasons,"Le contrôle d'admissibilité de lavaan échoue.")
  valid <- converged && identified && admissible && (!inference || se_available)
  status <- if (!converged) "nonconverged" else if (!identified) "unidentified" else if (!admissible) "inadmissible" else if (inference && !se_available) "no_inference" else "valid"
  list(valid=valid,status=status,converged=converged,identified=identified,
       identification_scope="local (rang au point estimé; pas une preuve d'unicité globale)",
       admissible=admissible,se_available=se_available,rank=rank,nfree=nfree,
       reasons=unique(reasons),warnings=unique(warnings),B=B,Sigma=Sigma,Psi=Psi)
}

# ── Échelles très différentes ────────────────────────────────────────────
# Au-delà d'un rapport de 1 000 entre la plus grande et la plus petite variance,
# lavaan avertit et peut ne plus inverser la matrice d'information (erreurs-types
# indisponibles). On repère les variables trop « grandes » et on propose de les
# diviser par une puissance de 10 : coefficients standardisés, χ² et R² inchangés.
SEUIL_ECHELLES <- 1000
UNITES_DIX <- c("dizaines", "centaines", "milliers", "dizaines de milliers",
                "centaines de milliers", "millions", "dizaines de millions", "centaines de millions", "milliards")
diagnostic_echelles <- function(d) {
  v <- vapply(d, function(x) if (is.numeric(x)) stats::var(x, na.rm = TRUE) else NA_real_, numeric(1))
  v <- v[is.finite(v) & v > 0]
  if (length(v) < 2) return(list(probleme = FALSE, ratio = 1, diviseurs = numeric()))
  ratio <- max(v) / min(v)
  l <- log10(sqrt(v)); ref <- min(l)
  k <- ifelse(l - ref > 1.5, pmin(9, floor(l - ref - 0.5)), 0)
  div <- 10^k[k > 0]; names(div) <- names(v)[k > 0]
  list(probleme = ratio > SEUIL_ECHELLES, ratio = ratio, var = v, diviseurs = div,
       plus_grande = names(v)[which.max(v)], plus_petite = names(v)[which.min(v)])
}
texte_diviseurs <- function(div, lib = identity) {
  if (!length(div)) return("")
  paste(sprintf("%s ÷ %s (en %s)", lib(names(div)),
                formatC(div, format = "d", big.mark = "\u00a0"), UNITES_DIX[round(log10(div))]), collapse = " ; ")
}
message_echelles <- function(diag, lib = identity) {
  sprintf(paste("Les variances des variables diffèrent d'un facteur d'environ %s (%s contre %s).",
                "Avec des échelles aussi éloignées, lavaan ne parvient pas toujours à calculer les erreurs-types.",
                "Changez l'unité des plus grandes variables : %s. Les coefficients standardisés, le χ² et les R² ne changent pas;",
                "seuls les coefficients b et les moyennes changent d'unité."),
          formatC(signif(diag$ratio, 2), format = "fg", big.mark = "\u00a0"),
          lib(diag$plus_grande), lib(diag$plus_petite), texte_diviseurs(diag$diviseurs, lib))
}

ajuster_chemins <- function(d, edges, vars_tous = names(d), covs = NULL, mi_cov = FALSE,
                           estimator = "ML", missing = "listwise") {
  vars <- vars_tous
  if (is.null(covs)) covs <- COV_VIDE
  opts <- tryCatch(options_analyse(estimator,missing),error=function(e)e)
  if (inherits(opts,"error")) return(statut_echec(conditionMessage(opts)))
  check <- tryCatch({
    verifier_specification(edges,vars,covs)
    if (!nrow(edges)) stop("Le modèle ne contient aucune flèche.")
    if (!all(vars %in% names(d))) stop("Variables absentes des données.")
    ds <- as.data.frame(d[,vars,drop=FALSE])
    if (!all(vapply(ds,is.numeric,logical(1)))) stop("Seules les variables numériques continues sont prises en charge.")
    if (any(vapply(ds,function(x)any(is.infinite(x)),logical(1)))) stop("Les données contiennent des valeurs infinies.")
    if (any(vapply(ds,function(x)sum(!is.na(x))<3 || !is.finite(stats::sd(x,na.rm=TRUE)) || stats::sd(x,na.rm=TRUE)==0,logical(1))))
      stop("Chaque variable doit avoir au moins trois observations et une variance positive.")
    ds
  },error=function(e)e)
  if (inherits(check,"error")) return(statut_echec(conditionMessage(check)))
  ds <- check; n_input <- nrow(ds); missing_count <- sum(is.na(as.matrix(ds)))
  if (opts$missing == "listwise") ds <- ds[stats::complete.cases(ds),,drop=FALSE]
  if (nrow(ds) < 3) return(statut_echec("Moins de trois observations utilisables."))
  echelles <- diagnostic_echelles(ds)
  syn <- paste(syntaxe_lavaan(edges,vars,covs),collapse="\n")
  avert <- character()
  fit <- tryCatch(withCallingHandlers(
    lavaan::sem(syn,data=ds,estimator=opts$estimator,
      missing=if (opts$missing=="fiml") "fiml" else "listwise",
      fixed.x=FALSE,meanstructure=TRUE,auto.cov.y=FALSE),
    warning=function(w){avert <<- c(avert,conditionMessage(w));invokeRestart("muffleWarning")}),error=function(e)e)
  if (inherits(fit,"error")) {
    if (echelles$probleme) { r <- statut_echec(message_echelles(echelles),warnings=avert); r$echelles <- echelles; return(r) }
    return(statut_echec(paste("Estimation impossible :",conditionMessage(fit)),warnings=avert))
  }
  diagnostic <- diagnostiquer_fit(fit,edges,vars,TRUE,avert)
  if (!diagnostic$valid && echelles$probleme)
    diagnostic$reasons <- c(message_echelles(echelles), diagnostic$reasons)
  n <- as.integer(lavaan::lavInspect(fit,"nobs"))
  base <- list(ok=diagnostic$valid,fit=fit,diagnostic=diagnostic,
    msg=paste(diagnostic$reasons,collapse=" "),non_ident=!diagnostic$identified,
    admissible=diagnostic$admissible,warnings=avert,vars=vars,edges=edges,covs=covs,
    n=n,n_input=n_input,missing_count=missing_count,
    sample_status=list(n_input=n_input,n_used=n,complete_cases=sum(complete.cases(check)),missing_values=missing_count),
    syntaxe=syn,options=opts,estimator=opts$estimator,missing=opts$missing,
    signature_modele=signature_modele(edges,vars,covs,opts),
    data_id=empreinte_objet(ds),sample_cov=if (!anyNA(ds)) stats::cov(ds) else NULL,
    arcs_bow=paires_arc(edges,covs),isoles=setdiff(vars,c(edges$de,edges$vers)),echelles=echelles,
    echelle="b : unités originales; beta : std.all (variances impliquées par le modèle)")
  if (!diagnostic$valid) return(base)
  pe <- lavaan::parameterEstimates(fit,standardized=TRUE)
  fm_names <- c("chisq","df","pvalue","cfi","tli","rmsea","rmsea.ci.lower","rmsea.ci.upper","srmr","aic","bic","npar")
  fm <- tryCatch(lavaan::fitMeasures(fit,fm_names),error=function(e)e)
  if (inherits(fm,"error")) {
    base$ok <- FALSE; base$diagnostic$valid <- FALSE; base$diagnostic$status <- "fit_measures_failed"
    base$msg <- paste("Indices d'ajustement indisponibles :",conditionMessage(fm)); return(base)
  }
  fm_standard <- fm
  # Les indices robustes sont affichés pour MLR, sans perdre les indices ML.
  if (opts$estimator=="MLR") {
    robust <- tryCatch(lavaan::fitMeasures(fit,c("chisq.scaled","pvalue.scaled","cfi.robust","tli.robust","rmsea.robust","rmsea.ci.lower.robust","rmsea.ci.upper.robust")),error=function(e)NULL)
    if (!is.null(robust)) {
      map <- c(chisq="chisq.scaled",pvalue="pvalue.scaled",cfi="cfi.robust",tli="tli.robust",rmsea="rmsea.robust",rmsea.ci.lower="rmsea.ci.lower.robust",rmsea.ci.upper="rmsea.ci.upper.robust")
      for (k in names(map)) if (is.finite(robust[map[k]])) fm[k] <- robust[map[k]]
    }
  }
  r2 <- lavaan::lavInspect(fit,"rsquare")
  rc <- lavaan::residuals(fit,type="cor")$cov
  mi <- tryCatch(lavaan::modindices(fit,sort.=TRUE),error=function(e)NULL)
  if (!is.null(mi) && nrow(mi)) {
    endo <- unique(edges$vers)
    garde_f <- mi$op=="~" & !mapply(function(l,r)cree_boucle(edges,r,l),mi$lhs,mi$rhs)
    garde_c <- mi_cov & mi$op=="~~" & mi$lhs!=mi$rhs & mi$lhs %in% endo & mi$rhs %in% endo
    mi <- mi[(garde_f|garde_c) & is.finite(mi$mi) & mi$mi>0,c("lhs","op","rhs","mi","sepc.all"),drop=FALSE]
  }
  pe_err <- pe[pe$op=="~~" & pe$lhs %in% unique(edges$vers),]
  rz <- tryCatch({z <- unclass(lavaan::lavResiduals(fit,type="cor.bentler")$cov.z); z[vars,vars]},error=function(e)NULL)
  c(base,list(pe=pe,fm=fm,fm_standard=fm_standard,r2=r2,rc=rc,rz=rz,mi=mi,
       err_var=setNames(pe_err$std.all[pe_err$lhs==pe_err$rhs],pe_err$lhs[pe_err$lhs==pe_err$rhs]),
       err_cov=data.frame(a=pe_err$lhs[pe_err$lhs!=pe_err$rhs],b=pe_err$rhs[pe_err$lhs!=pe_err$rhs],
          r=pe_err$std.all[pe_err$lhs!=pe_err$rhs],p=pe_err$pvalue[pe_err$lhs!=pe_err$rhs],stringsAsFactors=FALSE)))
}

# b et ses erreurs-types/IC sont en unités originales; beta est std.all.
coefs_fleches <- function(res) {
  pe <- res$pe[res$pe$op=="~",]
  idx <- match(paste(res$edges$de,res$edges$vers),paste(pe$rhs,pe$lhs))
  data.frame(res$edges,b=pe$est[idx],se=pe$se[idx],z=pe$z[idx],p=pe$pvalue[idx],
             beta=pe$std.all[idx],ci_lower=pe$ci.lower[idx],ci_upper=pe$ci.upper[idx],stringsAsFactors=FALSE)
}



# ── Effets : mêmes coefficients que le diagramme, y compris sous erreur de spécification ──
matrice_B <- function(edges, beta, vars) {
  B <- matrix(0,length(vars),length(vars),dimnames=list(vars,vars))
  if (nrow(edges)) B[cbind(edges$vers,edges$de)] <- beta
  B
}
effets_totaux <- function(B) solve(diag(nrow(B))-B)-diag(nrow(B))

# MCO sur les moments fournis : coefficients sur cette échelle, pas std.all.
betas_mco <- function(R, edges) {
  b <- numeric(nrow(edges))
  for (y in unique(edges$vers)) {
    i <- which(edges$vers==y); x <- edges$de[i]
    b[i] <- solve(R[x,x,drop=FALSE],R[x,y])
  }
  b
}
paires_structurelles <- function(edges, vars, indirect_seulement = FALSE) {
  paths <- matrix(FALSE,length(vars),length(vars),dimnames=list(vars,vars))
  long <- paths
  for (x in vars) {
    front <- x; seen <- character(); depth <- 0L
    while (length(front)) {
      depth <- depth+1L
      nx <- unique(edges$vers[edges$de %in% front])
      if (length(nx)) {
        paths[nx,x] <- TRUE
        if (depth >= 2L) long[nx,x] <- TRUE
      }
      front <- setdiff(nx,seen); seen <- union(seen,nx)
    }
  }
  if (indirect_seulement) which(long,arr.ind=TRUE) else which(paths,arr.ind=TRUE)
}

# Ajustement ponctuel natif pour données manquantes ou erreurs corrélées.
ajuster_points <- function(d, edges, vars, covs = NULL, missing = "listwise") {
  if (is.null(covs)) covs <- COV_VIDE
  if (missing=="listwise") d <- d[complete.cases(d[,vars,drop=FALSE]),vars,drop=FALSE]
  if (!anyNA(d[,vars,drop=FALSE]) && !nrow(covs))
    return(ajuste_rapide(stats::cov(d[,vars,drop=FALSE]),edges,vars,nrow(d)))
  syn <- paste(syntaxe_lavaan(edges,vars,covs),collapse="\n")
  warns <- character()
  f <- tryCatch(withCallingHandlers(lavaan::sem(syn,data=d[,vars,drop=FALSE],estimator="ML",
      missing=if (missing=="fiml") "fiml" else "listwise",fixed.x=FALSE,
      meanstructure=TRUE,auto.cov.y=FALSE,se="none",test="none"),
      warning=function(w){warns <<- c(warns,conditionMessage(w));invokeRestart("muffleWarning")}),error=function(e)e)
  if (inherits(f,"error")) return(statut_echec(conditionMessage(f)))
  diag <- diagnostiquer_fit(f,edges,vars,FALSE,warns)
  if (!diag$valid) return(statut_echec(paste(diag$reasons,collapse=" "),diag$status,warns))
  pe <- lavaan::parameterEstimates(f,standardized=TRUE)
  ix <- match(paste(edges$vers,"~",edges$de),paste(pe$lhs,pe$op,pe$rhs))
  list(ok=TRUE,b=pe$est[ix],beta=pe$std.all[ix],Sigma=diag$Sigma,
       B=diag$B,diagnostic=diag,fit=f)
}
betas_ml <- function(R, edges, covs, n) {
  a <- ajuste_ml(R,edges,colnames(R),n,covs)
  if (!isTRUE(a$ok)) stop(a$msg)
  a$beta
}
decomposer_effets <- function(d, edges, B_boot = 500, graine = 1, covs = NULL,
                             estimator = "ML", missing = "listwise", vars_tous = names(d)) {
  opts <- options_analyse(estimator,missing)
  vars <- vars_tous; if (is.null(covs)) covs <- COV_VIDE
  verifier_specification(edges,vars,covs)
  B_boot <- as.integer(B_boot)
  if (length(B_boot)!=1 || is.na(B_boot) || B_boot<2) stop("Au moins deux rééchantillonnages sont nécessaires.")
  d <- as.data.frame(d[,vars,drop=FALSE])
  if (opts$missing=="listwise") d <- d[complete.cases(d),,drop=FALSE]
  ref <- ajuster_chemins(d,edges,vars,covs,estimator=opts$estimator,missing=opts$missing)
  if (!isTRUE(ref$ok)) stop(ref$msg)
  c0 <- coefs_fleches(ref)
  Bs <- matrice_B(edges,c0$beta,vars); Br <- matrice_B(edges,c0$b,vars)
  Ts <- effets_totaux(Bs); Tr <- effets_totaux(Br)
  pairs <- paires_structurelles(edges,vars)
  if (!nrow(pairs)) return(NULL)
  k <- nrow(pairs); boot <- matrix(NA_real_,4*k,B_boot)
  failures <- character(); set.seed(graine)
  for (ib in seq_len(B_boot)) {
    db <- d[sample.int(nrow(d),nrow(d),replace=TRUE),,drop=FALSE]
    a <- tryCatch(ajuster_points(db,edges,vars,covs,opts$missing),error=function(e)statut_echec(conditionMessage(e)))
    if (!isTRUE(a$ok)) { failures <- c(failures,a$msg); next }
    Db <- matrice_B(edges,a$beta,vars); Dbr <- matrice_B(edges,a$b,vars)
    Tb <- effets_totaux(Db); Tbr <- effets_totaux(Dbr)
    vv <- c(Tb[pairs],Db[pairs],Tbr[pairs],Dbr[pairs])
    if (!all(is.finite(vv))) { failures <- c(failures,"Effet non fini."); next }
    boot[,ib] <- vv
  }
  valid <- colSums(is.finite(boot))==nrow(boot); successful <- sum(valid)
  usable <- successful>=max(2L,ceiling(.8*B_boot))
  ic <- function(x) {
    if (!usable) return(matrix(NA_real_,nrow(x),2))
    t(apply(x[,valid,drop=FALSE],1,stats::quantile,probs=c(.025,.975),names=FALSE))
  }
  tot <- boot[seq_len(k),,drop=FALSE]; direct <- boot[k+seq_len(k),,drop=FALSE]
  totr <- boot[2*k+seq_len(k),,drop=FALSE]; directr <- boot[3*k+seq_len(k),,drop=FALSE]
  ind <- tot-direct; indr <- totr-directr
  out <- data.frame(cause=colnames(Ts)[pairs[,2]],effet=rownames(Ts)[pairs[,1]],
    direct=Bs[pairs],indirect=Ts[pairs]-Bs[pairs],total=Ts[pairs],
    ind_lo=ic(ind)[,1],ind_hi=ic(ind)[,2],tot_lo=ic(tot)[,1],tot_hi=ic(tot)[,2],
    direct_b=Br[pairs],indirect_b=Tr[pairs]-Br[pairs],total_b=Tr[pairs],
    ind_b_lo=ic(indr)[,1],ind_b_hi=ic(indr)[,2],tot_b_lo=ic(totr)[,1],tot_b_hi=ic(totr)[,2],
    dir_lo=ic(direct)[,1],dir_hi=ic(direct)[,2],dir_b_lo=ic(directr)[,1],dir_b_hi=ic(directr)[,2],stringsAsFactors=FALSE)
  attr(out,"B") <- B_boot
  attr(out,"bootstrap") <- list(requested=B_boot,valid=successful,failed=B_boot-successful,
      seed=graine,estimator=opts$estimator,missing=opts$missing,convention="std.all")
  attr(out,"diagnostics") <- list(attempted=B_boot,successful=successful,failed=B_boot-successful,
    method="Bootstrap non paramétrique par lignes; IC percentile 95 %; std.all recalculé dans chaque échantillon",
    valid=usable,intervals_valid=usable,failure_reasons=as.list(table(failures)),
    warning=if (!usable) "Moins de 80 % des rééchantillonnages sont valides : IC non présentés." else if (successful<B_boot) "IC conditionnels aux ajustements valides; examiner les échecs." else if (B_boot<200) "Très peu de rééchantillonnages : résultat de démonstration." else "")
  attr(out,"data_id") <- ref$data_id
  attr(out,"signature_modele") <- ref$signature_modele
  out
}



# Effets ponctuels (sans bootstrap) : mêmes matrices et même convention std.all
# que decomposer_effets, calculés à partir de l'estimation courante. Les colonnes
# d'intervalles sont présentes et vides (NA).
effets_ponctuels <- function(res) {
  if (is.null(res) || !isTRUE(res$ok)) return(NULL)
  edges <- res$edges; vars <- res$vars
  c0 <- coefs_fleches(res)
  Bs <- matrice_B(edges, c0$beta, vars); Br <- matrice_B(edges, c0$b, vars)
  Ts <- effets_totaux(Bs); Tr <- effets_totaux(Br)
  pairs <- paires_structurelles(edges, vars)
  if (!nrow(pairs)) return(NULL)
  na <- rep(NA_real_, nrow(pairs))
  data.frame(cause = colnames(Ts)[pairs[, 2]], effet = rownames(Ts)[pairs[, 1]],
    direct = Bs[pairs], indirect = Ts[pairs] - Bs[pairs], total = Ts[pairs],
    ind_lo = na, ind_hi = na, tot_lo = na, tot_hi = na,
    direct_b = Br[pairs], indirect_b = Tr[pairs] - Br[pairs], total_b = Tr[pairs],
    ind_b_lo = na, ind_b_hi = na, tot_b_lo = na, tot_b_hi = na,
    dir_lo = na, dir_hi = na, dir_b_lo = na, dir_b_hi = na, stringsAsFactors = FALSE)
}
# Ordre d'affichage : paires reliées par au moins un chemin indirect d'abord
# (de l'indirect le plus fort au plus faible), puis les effets purement directs.
ordonner_effets <- function(e, edges) {
  if (is.null(e) || !nrow(e)) return(e)
  a <- attributes(e)[setdiff(names(attributes(e)), c("names", "row.names", "class"))]
  ind <- vapply(seq_len(nrow(e)), function(i)
    length(chemins_paire(edges, e$cause[i], e$effet[i], non_causal = FALSE)$ind) > 0, logical(1))
  e$a_indirect <- ind
  e <- e[order(!ind, -abs(e$indirect), -abs(e$total)), , drop = FALSE]
  rownames(e) <- NULL
  for (k in names(a)) attr(e, k) <- a[[k]]
  e
}

# ── Décomposition d'une corrélation (règle de traçage) ──────────────────
# r observé = r reproduit + résidu ; r reproduit = effet causal total
# (direct + indirect, si l'une est en amont de l'autre) + partie non causale
# (causes communes et corrélations non analysées entre exogènes).
decomposer_correlation <- function(res, x, y) {
  vars <- res$vars
  beta <- coefs_fleches(res)
  beta <- beta[match(paste(res$edges$de, res$edges$vers), paste(beta$de, beta$vers)), ]
  B <- matrice_B(res$edges, beta$beta, vars); Tt <- effets_totaux(B)
  Sig <- lavaan::lavInspect(res$fit, "cor.ov")[vars, vars]
  R <- lavaan::lavInspect(res$fit, "sampstat")$cov[vars, vars]; R <- cov2cor(R)
  pairs <- paires_structurelles(res$edges,vars)
  reaches <- function(a,b) any(pairs[,1]==match(b,vars) & pairs[,2]==match(a,vars))
  if (reaches(x,y)) { cause <- x; effet <- y }
  else if (reaches(y,x)) { cause <- y; effet <- x }
  else { cause <- x; effet <- y }
  direct <- B[effet, cause]; total <- Tt[effet, cause]
  list(cause = cause, effet = effet, r_obs = R[x, y], r_rep = Sig[x, y],
       direct = direct, indirect = total - direct,
       non_causal = Sig[x, y] - total, residu = R[x, y] - Sig[x, y])
}

# ── Comparaisons : familles de covariance, pas égalité accidentelle des scores ──
# Une covariance exogène libre est représentée par un DAG complet. Un bloc
# complet d'erreurs corrélées avec les mêmes parents externes admet également
# une régression triangulaire équivalente. Les autres configurations utilisent
# seulement des preuves d'inclusion paramétrique conservatrices.
dag_equivalent <- function(edges, vars, covs = NULL) {
  g <- matrix(FALSE,length(vars),length(vars),dimnames=list(vars,vars))
  if (nrow(edges)) g[cbind(edges$de,edges$vers)] <- TRUE
  exo <- sort(setdiff(unique(edges$de),unique(edges$vers)))
  if (length(exo)>1) for (i in seq_len(length(exo)-1L)) g[exo[i],exo[(i+1L):length(exo)]] <- TRUE
  if (!is.null(covs) && nrow(covs)) {
    cm <- matrix(FALSE,length(vars),length(vars),dimnames=list(vars,vars))
    cm[cbind(covs$a,covs$b)] <- TRUE; cm <- cm|t(cm)
    remaining <- unique(c(covs$a,covs$b))
    while (length(remaining)) {
      comp <- remaining[1]; last <- character()
      while (!setequal(comp,last)) { last <- comp; comp <- union(comp,vars[colSums(cm[comp,,drop=FALSE])>0]) }
      remaining <- setdiff(remaining,comp); comp <- sort(comp)
      if (sum(cm[comp,comp]) != length(comp)*(length(comp)-1)) return(NULL)
      if (any(g[comp,comp])) return(NULL)
      parents <- lapply(comp,function(v)sort(edges$de[edges$vers==v]))
      if (!all(vapply(parents,function(x)identical(x,parents[[1]]),logical(1)))) return(NULL)
      for (i in seq_len(length(comp)-1L)) g[comp[i],comp[(i+1L):length(comp)]] <- TRUE
    }
  }
  ij <- which(g,arr.ind=TRUE)
  if (is.null(ordre_topo(vars,vars[ij[,1]],vars[ij[,2]]))) return(NULL)
  g
}
descendants_dag <- function(g, node) {
  reached <- character(); front <- node
  while(length(front)) { nx <- colnames(g)[colSums(g[front,,drop=FALSE])>0];front<-setdiff(nx,reached);reached<-union(reached,nx) }
  reached
}
d_separe <- function(g, x, y, z = character()) {
  anc <- unique(c(x,y,z)); old <- character()
  while(!setequal(anc,old)) {old<-anc;anc<-union(anc,rownames(g)[rowSums(g[,anc,drop=FALSE])>0])}
  h <- g[anc,anc,drop=FALSE]; moral <- h|t(h)
  for (node in anc) {pa<-anc[h[,node]];if(length(pa)>1)moral[pa,pa]<-TRUE}
  keep<-setdiff(anc,z);moral<-moral[keep,keep,drop=FALSE]
  reached<-x;front<-x
  while(length(front)) {nx<-keep[colSums(moral[front,,drop=FALSE])>0];front<-setdiff(nx,reached);reached<-union(reached,nx)}
  !y %in% reached
}
implique_contraintes_dag <- function(a,b) {
  vars<-rownames(b)
  for(y in vars) {
    pa<-vars[b[,y]]
    nd<-setdiff(vars,c(y,pa,descendants_dag(b,y)))
    for(x in nd) if(!d_separe(a,y,x,pa))return(FALSE)
  }
  TRUE
}
relation_modeles <- function(e1,e2,vars,c1=NULL,c2=NULL) {
  s1<-signature_modele(e1,vars,c1);s2<-signature_modele(e2,vars,c2)
  if(identical(s1,s2))return(list(type="equivalent",restricted=NA_integer_,method="Spécifications identiques"))
  g1<-dag_equivalent(e1,vars,c1);g2<-dag_equivalent(e2,vars,c2)
  if(!is.null(g1)&&!is.null(g2)) {
    a_in_b<-implique_contraintes_dag(g1,g2);b_in_a<-implique_contraintes_dag(g2,g1)
    return(list(type=if(a_in_b&&b_in_a)"equivalent" else if(a_in_b||b_in_a)"nested" else "non_nested",
       restricted=if(xor(a_in_b,b_in_a))if(a_in_b)1L else 2L else NA_integer_,
       method="Contraintes d'indépendance des DAG gaussiens équivalents (d-séparation)"))
  }
  partition<-function(e)list(endo=sort(unique(e$vers)),exo=sort(setdiff(unique(e$de),e$vers)),iso=sort(setdiff(vars,c(e$de,e$vers))))
  if(identical(partition(e1),partition(e2))) {
    k1<-c(s1$edges,paste0("cov:",s1$covs));k2<-c(s2$edges,paste0("cov:",s2$covs))
    if(all(k1%in%k2)&&length(k1)<length(k2))return(list(type="nested",restricted=1L,method="Restrictions à zéro dans une paramétrisation commune"))
    if(all(k2%in%k1)&&length(k2)<length(k1))return(list(type="nested",restricted=2L,method="Restrictions à zéro dans une paramétrisation commune"))
  }
  list(type="undetermined",restricted=NA_integer_,method="Emboîtement/équivalence non établis dans le périmètre de preuve disponible")
}
emboites <- function(e1,e2,c1=NULL,c2=NULL,vars=NULL) {
  if(is.null(vars))vars<-sort(unique(c(e1$de,e1$vers,e2$de,e2$vers)))
  rel<-relation_modeles(e1,e2,vars,c1,c2)
  if(identical(rel$type,"nested"))rel$restricted else 0L
}
compare_modeles <- function(a,b) {
  unwrap<-function(x) {
    r<-if(!is.null(x$res))x$res else x
    if(is.null(r$data_id))r$data_id<-x$data_id
    if(is.null(r$data_id))r$data_id<-x$donnees
    if(is.null(r$fit))r$fit<-x$fit
    if(is.null(r$vars)&&!is.null(r$fit))r$vars<-lavaan::lavNames(r$fit,"ov")
    r
  }
  a<-unwrap(a);b<-unwrap(b)
  out<-list(ok=FALSE,type="invalid",message="Comparaison indisponible.",statistic=NA_real_,df=NA_real_,
    pvalue=NA_real_,restricted=NA_integer_,nested=FALSE,equivalent=FALSE,aic_comparable=FALSE,method="")
  if(isFALSE(a$ok)||isFALSE(b$ok)||is.null(a$fit)||is.null(b$fit)) {
    out$message<-"Deux estimations identifiées, convergées et admissibles sont nécessaires.";return(out)
  }
  if(!setequal(a$vars,b$vars)||is.null(a$data_id)||is.null(b$data_id)||!identical(a$data_id,b$data_id)||
     !identical(a$options,b$options)) {
    out$type<-"incomparable";out$message<-"Les modèles doivent utiliser exactement les mêmes données, variables et options d'estimation.";return(out)
  }
  rel<-relation_modeles(a$edges,b$edges,sort(a$vars),a$covs,b$covs)
  out$type<-rel$type;out$method<-rel$method;out$restricted<-rel$restricted;out$aic_comparable<-TRUE
  if(rel$type=="equivalent") {
    out$ok<-TRUE;out$equivalent<-TRUE
    out$message<-"Les familles de covariance sont équivalentes dans le modèle linéaire gaussien considéré. Cette conclusion repose sur leurs contraintes, pas sur la seule égalité du chi-carré. Le sens causal exige d'autres hypothèses ou données."
    return(out)
  }
  if(rel$type!="nested") {
    out$ok<-TRUE
    out$message<-if(rel$type=="non_nested")"Ces familles de modèles ne sont pas emboîtées : aucun test du chi-carré de différence n'est effectué. Les AIC/BIC peuvent être comparés sur cette vraisemblance jointe et ces mêmes données." else "L'emboîtement n'est pas établi pour cette configuration. Aucun test de différence n'est effectué. Les AIC/BIC restent descriptifs sur ces mêmes données et options."
    return(out)
  }
  models<-list(a,b);restricted<-models[[rel$restricted]];general<-models[[3L-rel$restricted]]
  ddf<-as.numeric(restricted$fm['df']-general$fm['df'])
  if(!is.finite(ddf)||ddf<=0) {
    out$type<-"undetermined";out$message<-"La différence de degrés de liberté n'est pas strictement positive : test de différence refusé.";return(out)
  }
  warns<-character()
  lr<-tryCatch(withCallingHandlers(lavaan::lavTestLRT(restricted$fit,general$fit),
      warning=function(w){warns<<-c(warns,conditionMessage(w));invokeRestart("muffleWarning")}),error=function(e)e)
  if(inherits(lr,"error")) {out$message<-paste("Test natif indisponible :",conditionMessage(lr));return(out)}
  nr<-which(is.finite(lr[["Chisq diff"]]))
  if(!length(nr)) {out$message<-"Le test natif n'a pas fourni de statistique valide.";return(out)}
  i<-tail(nr,1);stat<-as.numeric(lr[["Chisq diff"]][i]);pv<-as.numeric(lr[["Pr(>Chisq)"]][i])
  df<-as.numeric(lr[["Df diff"]][i])
  if(!all(is.finite(c(stat,pv,df)))||stat< -1e-7||df<=0) {out$message<-"Le test natif retourne un résultat invalide : comparaison inférentielle refusée.";return(out)}
  out$ok<-TRUE;out$nested<-TRUE;out$statistic<-max(stat,0);out$df<-df;out$pvalue<-pv;out$warnings<-warns
  out$method<-paste(rel$method,"; lavTestLRT",if(identical(a$options$estimator,"MLR"))"avec correction robuste" else "ML")
  out$message<-sprintf("Le modèle %d est le modèle restreint. Test de différence : Δχ² = %s, Δddl = %d, p %s. %s",rel$restricted,fr(out$statistic),as.integer(df),fpe(pv),
    if(pv<.05)"Les restrictions dégradent l'ajustement; leur pertinence scientifique reste à discuter." else "Les données ne mettent pas en évidence de dégradation; cela ne prouve pas l'absence d'effet.")
  out
}
comparer_modeles <- compare_modeles



# ── Lecture graduée de l'ajustement ──────────────────────────────────────
lecture_ajustement <- function(fm) {
  if (is.null(fm) || any(!is.finite(fm[c("df","cfi","rmsea","srmr")])))
    return(list(niveau="acceptable",texte="Certains indices sont indisponibles; examiner les diagnostics avant toute interprétation."))
  if (fm[["df"]] == 0)
    return(list(niveau = "sature", texte = paste(
      "Modèle saturé (0 degré de liberté) : il reproduit exactement les",
      "corrélations observées. Son ajustement ne peut pas être testé ; seuls",
      "les coefficients et les R² sont informatifs.")))
  bon <- c(fm[["cfi"]] >= .95, fm[["rmsea"]] <= .06, fm[["srmr"]] <= .08)
  niveau <- if (all(bon)) "bon" else if (sum(bon) >= 2 && fm[["cfi"]] >= .90) "acceptable" else "mauvais"
  list(niveau = niveau, texte = switch(niveau,
    bon = "Ces indices atteignent les repères affichés. Examinez aussi le chi-carré, les résidus, la précision et les hypothèses; ces seuils ne valident pas automatiquement le modèle.",
    acceptable = "Ajustement mitigé : certains indices sont satisfaisants, d'autres non. Regardez les résidus pour voir où le modèle échoue.",
    mauvais = "Plusieurs indices n'atteignent pas les repères affichés. Examinez les résidus, le plan de recherche, les degrés de liberté et la pertinence des écarts avant de modifier le modèle."))
}

fr <- function(x, d = 2) { x <- round(x, d) + 0; x[x == 0] <- 0; formatC(x, format = "f", digits = d, decimal.mark = ",") }
# Décimales d'un coefficient non standardisé, ligne par ligne : au moins 2, et
# assez pour que l'erreur-type garde un chiffre significatif (0,013 et 0,003
# plutôt que 0,01 et 0,00). Plafond de 5.
dec_se <- function(se) {
  d <- ifelse(is.finite(se) & se > 0, -floor(log10(se)), 2)
  as.integer(pmin(5, pmax(2, d)))
}
frd <- function(x, d) vapply(seq_along(x), function(i) if (is.na(x[i])) "\u2014" else fr(x[i], d[(i - 1) %% length(d) + 1]), "")
fp <- function(p) ifelse(p < .001, "<\u00a00,001", fr(p, 3))   # espace insécable : pas de coupure
fpe <- function(p) ifelse(p < .001, "<\u00a00,001", paste("=", fr(p, 3)))
# « de motivation », mais « d'effort » : élision devant voyelle
de_ <- function(x) { x <- tolower(x); ifelse(grepl("^[aeiouyéèêàâîôûh]", x), paste0("d'", x), paste("de", x)) }   # « p < 0,001 » ou « p = 0,042 »

# Voie fermée pour données complètes, ML normal et erreurs non corrélées.
# Le rééchelonnement (N-1)/N correspond à la covariance ML de lavaan.
ajuste_rapide <- function(S, edges, vars, N, inference = FALSE) {
  if (inference) return(ajuste_ml(S,edges,vars,N,COV_VIDE,inference=TRUE))
  tryCatch({
    verifier_specification(edges,vars,COV_VIDE)
    S <- as.matrix(S[vars,vars,drop=FALSE]); p <- length(vars)
    if (N<3 || !matrice_admissible(S)) stop("Covariance observée singulière ou non définie positive.")
    S <- S*(N-1)/N
    endo <- unique(edges$vers); exo <- setdiff(unique(edges$de),endo)
    iso <- setdiff(vars,c(endo,exo)); k <- length(exo)
    B <- matrix(0,p,p,dimnames=list(vars,vars)); Psi <- B
    Psi[exo,exo] <- S[exo,exo,drop=FALSE]
    for (v in iso) Psi[v,v] <- S[v,v]
    for (y in endo) {
      x <- edges$de[edges$vers==y]
      b <- solve(S[x,x,drop=FALSE],S[x,y]); B[y,x] <- b
      Psi[y,y] <- S[y,y]-sum(S[y,x]*b)
    }
    A <- solve(diag(p)-B); Sig <- A %*% Psi %*% t(A); dimnames(Sig) <- list(vars,vars)
    if (!matrice_admissible(Psi) || !matrice_admissible(Sig)) stop("Covariance résiduelle ou impliquée inadmissible.")
    Fml <- function(M) {
      if (!matrice_admissible(M)) return(NA_real_)
      as.numeric(determinant(M,logarithm=TRUE)$modulus-determinant(S,logarithm=TRUE)$modulus)+sum(diag(S%*%solve(M)))-p
    }
    chi <- max(0,N*Fml(Sig)); df <- ddl_modele(edges,vars)
    S0 <- diag(diag(S));dimnames(S0)<-dimnames(S); S0[exo,exo] <- S[exo,exo,drop=FALSE]
    chi0 <- max(0,N*Fml(S0)); df0 <- p*(p+1)/2-k*(k+1)/2-(p-k)
    cfi <- if (df==0) 1 else 1-max(chi-df,0)/max(chi0-df0,chi-df,1e-12)
    rmsea <- if (df==0) 0 else sqrt(max(chi-df,0)/(df*N))
    sdv <- sqrt(diag(Sig)); raw <- B[cbind(edges$vers,edges$de)]
    beta <- raw*sdv[edges$de]/sdv[edges$vers]
    list(ok=TRUE,chisq=chi,df=df,pvalue=if(df>0)stats::pchisq(chi,df,lower.tail=FALSE) else NA_real_,
      cfi=cfi,rmsea=rmsea,beta=unname(beta),b=unname(raw),Sigma=Sig,B=B,Psi=Psi,
      diagnostic=list(valid=TRUE,converged=TRUE,identified=TRUE,admissible=TRUE,
                      status="valid",method="MCO/ML exact sur modèle acyclique sans erreurs corrélées"))
  },error=function(e)statut_echec(conditionMessage(e)))
}

# Erreurs corrélées ou inférence : moteur lavaan de référence. Aucun résultat
# d'un optimiseur non convergé ou d'une solution inadmissible n'est conservé.
ajuste_ml <- function(S, edges, vars, N, covs = NULL, inference = FALSE, estimator = "ML") {
  if (is.null(covs)) covs <- COV_VIDE
  tryCatch({
    verifier_specification(edges,vars,covs)
    S <- as.matrix(S[vars,vars,drop=FALSE])
    if (N<3 || !matrice_admissible(S)) stop("Covariance observée singulière ou non définie positive.")
    warns <- character()
    f <- withCallingHandlers(lavaan::sem(paste(syntaxe_lavaan(edges,vars,covs),collapse="\n"),
      sample.cov=S,sample.mean=setNames(rep(0,length(vars)),vars),sample.nobs=N,
      sample.cov.rescale=TRUE,estimator=estimator,fixed.x=FALSE,meanstructure=TRUE,
      auto.cov.y=FALSE,se=if(inference) "standard" else "none",test="standard"),
      warning=function(w){warns <<- c(warns,conditionMessage(w));invokeRestart("muffleWarning")})
    dg <- diagnostiquer_fit(f,edges,vars,inference,warns)
    if (!dg$valid) return(statut_echec(paste(dg$reasons,collapse=" "),dg$status,warns))
    pe <- lavaan::parameterEstimates(f,standardized=TRUE)
    ix <- match(paste(edges$vers,"~",edges$de),paste(pe$lhs,pe$op,pe$rhs))
    fm <- lavaan::fitMeasures(f,c("chisq","df","pvalue","cfi","rmsea"))
    list(ok=TRUE,chisq=unname(fm['chisq']),df=unname(fm['df']),pvalue=unname(fm['pvalue']),
         cfi=unname(fm['cfi']),rmsea=unname(fm['rmsea']),beta=pe$std.all[ix],b=pe$est[ix],
         se=if(inference)pe$se[ix] else NULL,p=if(inference)pe$pvalue[ix] else NULL,
         ci_lower=if(inference)pe$ci.lower[ix] else NULL,ci_upper=if(inference)pe$ci.upper[ix] else NULL,
         Sigma=dg$Sigma,B=dg$B,Psi=dg$Psi,diagnostic=dg,fit=f,pe=pe)
  },error=function(e)statut_echec(conditionMessage(e)))
}
ajuste_modele <- function(S, edges, vars, N, covs = NULL, inference = FALSE)
  if ((is.null(covs)||!nrow(covs)) && !inference) ajuste_rapide(S,edges,vars,N) else ajuste_ml(S,edges,vars,N,covs,inference)



# ── Chemins reliant deux variables (pour le surlignage du diagramme) ────
# Renvoie les flèches du chemin direct, celles des chemins indirects (causaux)
# et celles des chemins non causaux (causes communes, corrélations entre
# exogènes), sous forme de clés « de>vers » ; les arcs sous forme « a~b ».
chemins_paire <- function(edges, x, y, non_causal = TRUE, covs = NULL) {
  parcours <- function(v, e, sens) {           # descendants (sens = 1) ou ancêtres (-1)
    out <- character(0); front <- v
    while (length(front)) {
      nx <- if (sens > 0) e$vers[e$de %in% front] else e$de[e$vers %in% front]
      nx <- setdiff(nx, out); out <- c(out, nx); front <- nx
    }
    out
  }
  if (x %in% parcours(y, edges, -1)) { ca <- x; ef <- y }
  else if (y %in% parcours(x, edges, -1)) { ca <- y; ef <- x }
  else { ca <- x; ef <- y }
  cle <- paste(edges$de, edges$vers, sep = ">")
  Dc <- parcours(ca, edges, 1); Ae <- parcours(ef, edges, -1)
  causal <- (edges$de == ca | edges$de %in% intersect(Dc, Ae)) & (edges$vers == ef | edges$vers %in% intersect(Dc, Ae)) &
            (edges$de %in% c(ca, Dc)) & ca %in% Ae
  direct <- edges$de == ca & edges$vers == ef
  res <- list(cause = ca, effet = ef, dir = cle[direct], ind = cle[causal & !direct], nc = character(0),
              arcs = character(0), noeuds = c(x, y))
  if (!non_causal) return(res)
  # Côté effet : chemins qui ne passent pas par la cause
  e2 <- edges[edges$de != ca & edges$vers != ca, , drop = FALSE]
  Ac <- parcours(ca, edges, -1); Ae2 <- parcours(ef, e2, -1)
  exo <- setdiff(unique(edges$de), edges$vers)
  arcs <- character(0); src <- intersect(Ac, Ae2)
  for (u in intersect(exo, c(ca, Ac))) for (w in intersect(exo, c(ef, Ae2))) if (u != w) {
    arcs <- c(arcs, paste(sort(c(u, w)), collapse = "~")); src <- c(src, u, w)
  }
  # Erreurs corrélées : une cause commune non mesurée en amont des deux variables
  if (!is.null(covs)) for (k in seq_len(nrow(covs))) {
    u <- covs$a[k]; w <- covs$b[k]
    if ((u %in% c(ca, Ac) && w %in% c(ef, Ae2)) || (w %in% c(ca, Ac) && u %in% c(ef, Ae2))) {
      arcs <- c(arcs, paste0("e:", paste(sort(c(u, w)), collapse = "~"))); src <- c(src, u, w)
    }
  }
  src <- unique(src)
  if (length(src)) {
    Dsrc <- parcours(src, edges, 1); Dsrc2 <- parcours(src, e2, 1)
    cote_c <- edges$vers %in% intersect(c(ca, Ac), Dsrc) & edges$de %in% c(src, Dsrc) & edges$de %in% Ac
    k2 <- paste(e2$de, e2$vers, sep = ">")
    cote_e <- k2[e2$vers %in% intersect(c(ef, Ae2), Dsrc2) & e2$de %in% c(src, Dsrc2)]
    res$nc <- setdiff(unique(c(cle[cote_c], cote_e)), c(res$dir, res$ind))
  }
  res$arcs <- unique(arcs)
  res
}

# ── Réplications : cible explicite, échecs et incertitude Monte-Carlo ─────
resume_proportion <- function(x) {
  x<-x[!is.na(x)];n<-length(x)
  if(!n)return(c(estimate=NA_real_,mcse=NA_real_,n=0,lower=NA_real_,upper=NA_real_))
  p<-mean(x);interval<-stats::binom.test(sum(x),n)$conf.int
  c(estimate=p,mcse=sqrt(p*(1-p)/n),n=n,lower=interval[1],upper=interval[2])
}
inference_indirecte <- function(fit,edges,vars) {
  pe<-lavaan::parameterEstimates(fit);pt<-lavaan::parTable(fit)
  ix<-match(paste(edges$vers,"~",edges$de),paste(pe$lhs,pe$op,pe$rhs))
  ip<-match(paste(edges$vers,"~",edges$de),paste(pt$lhs,pt$op,pt$rhs))
  free<-pt$free[ip];V<-as.matrix(lavaan::lavInspect(fit,"vcov"))[free,free,drop=FALSE]
  B<-matrice_B(edges,pe$est[ix],vars);A<-solve(diag(length(vars))-B);dimnames(A)<-list(vars,vars)
  T<-A-diag(length(vars));pairs<-paires_structurelles(edges,vars,TRUE)
  if(!nrow(pairs))return(data.frame())
  rows<-lapply(seq_len(nrow(pairs)),function(i){
    y<-vars[pairs[i,1]];x<-vars[pairs[i,2]]
    gradient<-A[y,edges$vers]*A[edges$de,x]-as.numeric(edges$de==x & edges$vers==y)
    variance<-drop(t(gradient)%*%V%*%gradient)
    se<-if(is.finite(variance)&&variance>= -1e-10)sqrt(max(variance,0)) else NA_real_
    est<-T[y,x]-B[y,x]
    data.frame(cause=x,effet=y,estimate=est,se=se,
      lower=est-stats::qnorm(.975)*se,upper=est+stats::qnorm(.975)*se,
      p=if(is.finite(se)&&se>0)2*stats::pnorm(-abs(est/se)) else NA_real_,stringsAsFactors=FALSE)
  })
  do.call(rbind,rows)
}
repliquer <- function(cle,edges_u,vars_u,n,R=200,graine=1,covs_u=NULL,
                      inference=TRUE,estimator="ML",alpha=.05) {
  if(!cle%in%names(SCENARIOS))stop("La réplication nécessite un générateur de scénario connu.")
  opts<-options_analyse(estimator,"listwise")
  if(!is.finite(alpha)||alpha<=0||alpha>=1)stop("Seuil alpha invalide.")
  if(!is.finite(n)||n<=length(vars_u)+1||!is.finite(R)||R<2)stop("Effectif ou nombre de réplications insuffisant.")
  n<-as.integer(n);R<-as.integer(R)
  sc<-SCENARIOS[[cle]];vt<-sc$vars$nom
  Sig<-cov_vraie(sc)*outer(sc$vars$et,sc$vars$et);dimnames(Sig)<-list(vt,vt)
  ev<-sc$vrai[,c("de","vers")];cv<-vrai_cov(sc);if(is.null(covs_u))covs_u<-COV_VIDE
  verifier_specification(edges_u,vars_u,covs_u)
  ref_n<-10000L;ref<-ajuste_modele(Sig,edges_u,vars_u,ref_n,covs_u,FALSE)
  if(!isTRUE(ref$ok))stop(paste("Cible de population non estimable :",ref$msg))
  target_beta<-ref$beta;target_b<-ref$b
  target_B<-matrice_B(edges_u,target_b,vars_u);target_T<-effets_totaux(target_B)
  ipairs<-paires_structurelles(edges_u,vars_u,TRUE)
  target_ind<-if(nrow(ipairs))target_T[ipairs]-target_B[ipairs] else numeric()
  ix_names<-if(nrow(ipairs))paste(vars_u[ipairs[,2]],vars_u[ipairs[,1]],sep=">") else character()
  population_distance<-max(abs(ref$Sigma*ref_n/(ref_n-1)-Sig[vars_u,vars_u,drop=FALSE])/
    sqrt(outer(diag(Sig[vars_u,vars_u,drop=FALSE]),diag(Sig[vars_u,vars_u,drop=FALSE]))))
  u<-v<-matrix(NA_real_,R,4,dimnames=list(NULL,c("chisq","pvalue","cfi","rmsea")))
  be<-raw<-se<-lo<-hi<-pv<-matrix(NA_real_,R,nrow(edges_u))
  ind<-indse<-indlo<-indhi<-indpv<-matrix(NA_real_,R,nrow(ipairs))
  valid_u<-valid_v<-rep(FALSE,R);failure_log<-list();set.seed(graine)
  for(rep_id in seq_len(R)) {
    d<-as.data.frame(MASS::mvrnorm(n,sc$vars$moy,Sig));names(d)<-vt
    S<-stats::cov(d)
    if(inference || opts$estimator=="MLR") {
      a<-tryCatch(ajuster_chemins(d,edges_u,vars_u,covs_u,estimator=opts$estimator),error=function(e)statut_echec(conditionMessage(e)))
      if(isTRUE(a$ok)) {
        cf<-coefs_fleches(a)
        b_a<-list(chisq=a$fm['chisq'],pvalue=a$fm['pvalue'],cfi=a$fm['cfi'],rmsea=a$fm['rmsea'])
        se[rep_id,]<-cf$se;lo[rep_id,]<-cf$ci_lower;hi[rep_id,]<-cf$ci_upper;pv[rep_id,]<-cf$p
        beta_a<-cf$beta;raw_a<-cf$b
        if(nrow(ipairs)) {
          ie<-tryCatch(inference_indirecte(a$fit,edges_u,vars_u),error=function(e)NULL)
          if(!is.null(ie)&&nrow(ie)) {
            ii<-match(ix_names,paste(ie$cause,ie$effet,sep=">"))
            ind[rep_id,]<-ie$estimate[ii];indse[rep_id,]<-ie$se[ii]
            # L'inférence de planification utilise le seuil alpha demandé.
            indlo[rep_id,]<-ie$estimate[ii]-stats::qnorm(1-alpha/2)*ie$se[ii]
            indhi[rep_id,]<-ie$estimate[ii]+stats::qnorm(1-alpha/2)*ie$se[ii];indpv[rep_id,]<-ie$p[ii]
          }
        }
        lo[rep_id,]<-cf$b-stats::qnorm(1-alpha/2)*cf$se
        hi[rep_id,]<-cf$b+stats::qnorm(1-alpha/2)*cf$se
      }
    } else {
      a<-tryCatch(ajuste_modele(S,edges_u,vars_u,n,covs_u),error=function(e)statut_echec(conditionMessage(e)))
      if(isTRUE(a$ok)){b_a<-a;beta_a<-a$beta;raw_a<-a$b}
    }
    if(isTRUE(a$ok)) {
      u[rep_id,]<-unlist(b_a[c("chisq","pvalue","cfi","rmsea")]);be[rep_id,]<-beta_a;raw[rep_id,]<-raw_a;valid_u[rep_id]<-TRUE
      if(!inference && nrow(ipairs)) {
        bmat<-matrice_B(edges_u,raw_a,vars_u);ind[rep_id,]<-effets_totaux(bmat)[ipairs]-bmat[ipairs]
      }
    } else failure_log[[length(failure_log)+1L]]<-data.frame(replication=rep_id,model="candidat",reason=a$msg,stringsAsFactors=FALSE)
    b<-tryCatch({
      if(opts$estimator=="MLR") {
        native<-ajuster_chemins(d,ev,vt,cv,estimator="MLR")
        if(isTRUE(native$ok))list(ok=TRUE,chisq=native$fm["chisq"],pvalue=native$fm["pvalue"],cfi=native$fm["cfi"],rmsea=native$fm["rmsea"]) else native
      } else ajuste_modele(S,ev,vt,n,cv)
    },error=function(e)statut_echec(conditionMessage(e)))
    if(isTRUE(b$ok)){v[rep_id,]<-unlist(b[c("chisq","pvalue","cfi","rmsea")]);valid_v[rep_id]<-TRUE}
    else failure_log[[length(failure_log)+1L]]<-data.frame(replication=rep_id,model="generateur",reason=b$msg,stringsAsFactors=FALSE)
  }
  avg<-function(x)if(any(is.finite(x)))mean(x[is.finite(x)]) else NA_real_
  sdev<-function(x)if(sum(is.finite(x))>1)stats::sd(x[is.finite(x)]) else NA_real_
  mcavg<-function(x)sdev(x)/sqrt(sum(is.finite(x)))
  parameters<-do.call(rbind,lapply(seq_len(nrow(edges_u)),function(j){
    use<-is.finite(raw[,j]);inf<-use & is.finite(se[,j]) & se[,j]>0
    power<-resume_proportion(if(inference)pv[inf,j]<alpha else logical())
    coverage<-resume_proportion(if(inference)lo[inf,j]<=target_b[j] & hi[inf,j]>=target_b[j] else logical())
    data.frame(de=edges_u$de[j],vers=edges_u$vers[j],target_b=target_b[j],target_beta=target_beta[j],
      mean_b=avg(raw[,j]),mean_beta=avg(be[,j]),bias_b=avg(raw[,j])-target_b[j],bias_beta=avg(be[,j])-target_beta[j],
      mcse_bias_b=mcavg(raw[,j]),mcse_bias_beta=mcavg(be[,j]),empirical_sd_b=sdev(raw[,j]),mean_se_b=avg(se[,j]),
      power=unname(power['estimate']),power_mcse=unname(power['mcse']),coverage=unname(coverage['estimate']),coverage_mcse=unname(coverage['mcse']),
      valid=sum(if(inference)inf else use),failed=R-sum(if(inference)inf else use),
      power_lower=unname(power['lower']),power_upper=unname(power['upper']),
      coverage_lower=unname(coverage['lower']),coverage_upper=unname(coverage['upper']),
      method=if(inference)paste0("Tests et IC Wald par réplication sur b (",opts$estimator,"); cible : projection du modèle candidat") else "Distribution ponctuelle; inférence non calculée",stringsAsFactors=FALSE)
  }))
  indirects<-if(!nrow(ipairs))data.frame() else do.call(rbind,lapply(seq_len(nrow(ipairs)),function(j){
    use<-is.finite(ind[,j]);inf<-use & is.finite(indse[,j]) & indse[,j]>0
    power<-resume_proportion(if(inference)indpv[inf,j]<alpha else logical())
    coverage<-resume_proportion(if(inference)indlo[inf,j]<=target_ind[j] & indhi[inf,j]>=target_ind[j] else logical())
    data.frame(cause=vars_u[ipairs[j,2]],effet=vars_u[ipairs[j,1]],target=target_ind[j],mean=avg(ind[,j]),
      bias=avg(ind[,j])-target_ind[j],mcse_bias=mcavg(ind[,j]),empirical_sd=sdev(ind[,j]),mean_se=avg(indse[,j]),
      power=unname(power['estimate']),power_mcse=unname(power['mcse']),coverage=unname(coverage['estimate']),coverage_mcse=unname(coverage['mcse']),
      valid=sum(if(inference)inf else use),failed=R-sum(if(inference)inf else use),
      power_lower=unname(power['lower']),power_upper=unname(power['upper']),
      coverage_lower=unname(coverage['lower']),coverage_upper=unname(coverage['upper']),
      method=if(inference)"IC Wald/delta sur indirect en unités originales, approximation de planification (pas bootstrap)" else "Distribution ponctuelle; inférence non calculée",stringsAsFactors=FALSE)
  }))
  make_summary<-function(label,values,valid){
    pp<-resume_proportion(values[valid,"pvalue"]<alpha)
    data.frame(model=label,attempted=R,valid=sum(valid),failed=R-sum(valid),rejection=unname(pp['estimate']),rejection_mcse=unname(pp['mcse']),rejection_lower=unname(pp['lower']),rejection_upper=unname(pp['upper']),stringsAsFactors=FALSE)
  }
  summary<-rbind(make_summary("Candidat",u,valid_u),make_summary("Générateur",v,valid_v))
  match_gen<-match(paste(edges_u$de,edges_u$vers),paste(sc$vrai$de,sc$vrai$vers))
  list(u=as.data.frame(u),v=as.data.frame(v),beta=be,b=raw,se=se,pvalue=pv,edges=edges_u,n=n,R=R,
    df_u=ddl_modele(edges_u,vars_u,covs_u),df_v=ddl_modele(ev,vt,cv),
    vrai_beta=target_beta,reference_beta=target_beta,reference_b=target_b,generator_beta=sc$vrai$beta[match_gen],
    population_compatible=population_distance<1e-6,population_distance=population_distance,
    diagnostics=list(attempted=R,successful=sum(valid_u),failed=R-sum(valid_u),generator_successful=sum(valid_v),
      generator_failed=R-sum(valid_v),inference=inference,method="Cible : projection ML du modèle candidat sur la covariance du générateur; échecs exclus et dénominateurs annoncés"),
    summary=summary,parameter_summary=parameters,indirect_summary=indirects,
    failure_log=if(length(failure_log))do.call(rbind,failure_log) else data.frame(),
    options=list(estimator=opts$estimator,alpha=alpha,inference=inference,seed=graine),
    source=if(est_publie(cle))"Simulation sous le modèle estimé sur les moments publiés, pas réplication des observations originales" else "Générateur normal du scénario, paramètres de population connus")
}


# ── Missions guidées ─────────────────────────────────────────────────────
# Chaque mission : un énoncé, un test sur le contexte courant (ctx) et une
# leçon affichée une fois la mission réussie. ctx contient : e (flèches du
# modèle estimé), fm (indices d'ajustement ou NULL), masques (variables non
# mesurées), memo (modèles mémorisés), isoles, vrai (flèches du vrai modèle).
a_fleche <- function(ctx, de, vers) any(ctx$e$de == de & ctx$e$vers == vers)
a_fleches <- function(ctx, de, vers) all(mapply(function(a, b) a_fleche(ctx, a, b), de, vers))
non_sature <- function(ctx) !is.null(ctx$fm) && ctx$fm[["df"]] > 0
bon_ajust <- function(ctx) !is.null(ctx$fm) && ctx$fm[["df"]] > 0 && ctx$fm[["cfi"]] >= .95 && ctx$fm[["srmr"]] <= .08
meme_modele <- function(e1, e2, c1 = NULL, c2 = NULL)
  setequal(paste(e1$de, e1$vers), paste(e2$de, e2$vers)) && setequal(cle_cov(c1), cle_cov(c2))
paires_memo <- function(ctx, test) {
  m <- ctx$memo; if (length(m) < 2) return(FALSE)
  for (i in 1:(length(m) - 1)) for (j in (i + 1):length(m)) {
    a <- m[[i]]; b <- m[[j]]
    if (identical(a$donnees, b$donnees) && test(a, b)) return(TRUE)
  }
  FALSE
}
m_equivalents <- list(
  texte = "Construisez et mémorisez deux représentations dont les contraintes sont équivalentes. Utilisez Comparer pour vérifier la structure, puis expliquez pourquoi le sens causal demande une autre information.",
  test = function(ctx) paires_memo(ctx,function(a,b) !meme_modele(a$edges,b$edges,a$covs,b$covs) &&
    isTRUE(compare_modeles(a,b)$equivalent)),
  retenir = "L'équivalence porte sur les familles de covariance, pas sur une simple égalité de chi-carré. Le plan de recherche et les hypothèses causales permettent de discuter le sens des flèches.")
m_emboite <- list(
  texte = "Justifiez une modification, mémorisez le modèle avant et après, puis examinez le test de différence autorisé dans Comparer.",
  test = function(ctx) paires_memo(ctx,function(a,b) {
    cp <- compare_modeles(a,b)
    isTRUE(cp$ok) && isTRUE(cp$nested) && is.finite(cp$pvalue) && cp$pvalue<.05
  }),
  retenir = "Le test évalue les restrictions d'un modèle emboîté sur les mêmes données et options. Une amélioration statistique ne remplace pas la justification théorique; une modification guidée par les données reste exploratoire.")
m_vrai <- list(
  texte = "Retrouvez exactement le modèle qui a généré les données, avec toutes les variables mesurées.",
  test = function(ctx) !length(ctx$masques) && meme_modele(ctx$e, ctx$vrai, ctx$covs, ctx$vrai_cov),
  retenir = "Vous l'avez retrouvé à partir des résidus, des indices de modification et de la théorie. Dans une vraie recherche, personne ne vous confirmerait que c'est le bon : un modèle bien ajusté reste une hypothèse.")

# Deux modèles mémorisés qui ne diffèrent que par la flèche de → vers ;
# signif = TRUE si le Δχ² doit être significatif, FALSE s'il ne doit pas l'être.
paire_fleche <- function(ctx,de,vers,signif) paires_memo(ctx,function(a,b) {
  ka<-paste(a$edges$de,a$edges$vers);kb<-paste(b$edges$de,b$edges$vers);f<-paste(de,vers)
  diff_ok<-setequal(union(setdiff(ka,kb),setdiff(kb,ka)),f) && setequal(cle_cov(a$covs),cle_cov(b$covs))
  cp<-compare_modeles(a,b)
  diff_ok && isTRUE(cp$ok) && isTRUE(cp$nested) && is.finite(cp$pvalue) && ((cp$pvalue<.05)==signif)
})

MISSIONS <- list(
  reussite = list(
    list(texte = "Le modèle de départ s'ajuste mal. En ajoutant une seule flèche, obtenez CFI ≥ 0,95 et SRMR ≤ 0,08.",
         test = function(ctx) !length(ctx$masques) && bon_ajust(ctx) && nrow(ctx$e) == 5 &&
           a_fleches(ctx, SCENARIOS$reussite$depart$de, SCENARIOS$reussite$depart$vers),
         retenir = "Une seule flèche manquante (le lien direct du statut socio-économique à la réussite) suffisait à faire échouer le modèle. Les résidus et les indices de modification la désignaient tous les deux."),
    list(texte = "Montrez que l'effet du statut socio-économique sur la réussite est à la fois direct et indirect (par la motivation), puis calculez-le dans l'onglet Effets indirects.",
         test = function(ctx) non_sature(ctx) && a_fleche(ctx, "SSE", "Reussite") && a_fleche(ctx, "SSE", "Motivation") &&
           "Reussite" %in% { e <- ctx$e; out <- "Motivation"; repeat { nx <- setdiff(e$vers[e$de %in% out], out); if (!length(nx)) break; out <- c(out, nx) }; out },
         retenir = "Médiation partielle : une part de l'effet du milieu familial passe par la motivation (et l'effort), une autre part emprunte un chemin direct, c'est-à-dire des mécanismes que le modèle ne mesure pas."),
    m_equivalents, m_vrai),
  plage = list(
    list(texte = "Le modèle de départ dit que les glaces causent les sauvetages. Trouvez un modèle qui s'ajuste bien (CFI ≥ 0,95, SRMR ≤ 0,08) sans aucune flèche Glaces → Sauvetages.",
         test = function(ctx) !length(ctx$masques) && !length(ctx$isoles) && bon_ajust(ctx) && !a_fleche(ctx, "Glaces", "Sauvetages"),
         retenir = "La corrélation entre glaces et sauvetages est entièrement expliquée par une cause commune, la température : c'est une corrélation fallacieuse."),
    list(texte = "Décochez Température et Fréquentation des plages (une étude qui ne les aurait pas mesurées) et gardez la flèche Glaces → Sauvetages. Que vaut son β ?",
         test = function(ctx) all(c("Temperature", "Plage") %in% ctx$masques) && a_fleche(ctx, "Glaces", "Sauvetages"),
         retenir = "β est fort et très significatif… alors que l'effet réel est nul. Le modèle est saturé : aucun indice d'ajustement, aucun résidu ne peut révéler la cause commune oubliée."),
    list(texte = "Décochez seulement Fréquentation des plages. Trouvez un modèle qui s'ajuste bien (CFI ≥ 0,95, SRMR ≤ 0,08).",
         test = function(ctx) identical(sort(ctx$masques), "Plage") && bon_ajust(ctx) && a_fleche(ctx, "Temperature", "Sauvetages"),
         retenir = "Le médiateur n'étant pas mesuré, son effet indirect apparaît comme un effet direct Température → Sauvetages. « Direct » veut toujours dire « direct parmi les variables mesurées »."),
    m_vrai),
  formation = list(
    m_emboite,
    list(texte = "Montrez que l'effet des heures de formation sur l'attitude est à la fois direct et indirect (par les connaissances).",
         test = function(ctx) non_sature(ctx) && !length(ctx$masques) && a_fleches(ctx, c("Heures", "Heures", "Connaissances"), c("Attitude", "Connaissances", "Attitude")),
         retenir = "La formation agit sur l'attitude de deux façons : en augmentant les connaissances, et par une autre voie que le modèle ne détaille pas. La somme des deux est l'effet total (onglet Effets indirects)."),
    list(texte = "Décochez Connaissances et gardez la flèche Heures → Attitude. Comparez son β à celui obtenu quand Connaissances est mesurée.",
         test = function(ctx) "Connaissances" %in% ctx$masques && a_fleche(ctx, "Heures", "Attitude"),
         retenir = "Sans le médiateur, la flèche Heures → Attitude porte tout l'effet (direct + indirect) : son β grimpe. La valeur d'un « effet direct » dépend toujours des variables incluses dans le modèle."),
    m_vrai),
  travail = list(
    list(texte = "Ajoutez au modèle de départ la seule flèche qui fait baisser le plus le χ² (voir les indices de modification) et vérifiez qu'elle a un sens.",
         test = function(ctx) !length(ctx$masques) && nrow(ctx$e) == 5 &&
           a_fleches(ctx, c(SCENARIOS$travail$depart$de, "Autonomie"), c(SCENARIOS$travail$depart$vers, "Quitter")),
         retenir = "L'autonomie réduit l'intention de quitter directement, pas seulement en passant par le stress et l'épuisement. Les indices de modification l'avaient repéré ; la théorie le rend plausible."),
    list(texte = "Obtenez un modèle où l'autonomie diminue l'intention de quitter à la fois directement et en passant par le stress, puis l'épuisement.",
         test = function(ctx) non_sature(ctx) && a_fleches(ctx, c("Autonomie", "Stress", "Epuisement", "Autonomie"), c("Stress", "Epuisement", "Quitter", "Quitter")),
         retenir = "L'effet indirect est le produit des β le long du chemin : (−) × (+) × (+) = négatif. Plus d'autonomie, moins de stress, moins d'épuisement, donc moins d'envie de partir."),
    m_equivalents, m_vrai),
  bienetre = list(
    list(texte = "Cochez « Mode avancé », puis corrélez les erreurs de deux variables (cliquez un cercle d'erreur, puis un autre) pour obtenir CFI ≥ 0,95 et SRMR ≤ 0,08, sans ajouter de flèche.",
         test = function(ctx) bon_ajust(ctx) && nrow(ctx$covs) > 0 && nrow(ctx$e) == 4 &&
           a_fleches(ctx, SCENARIOS$bienetre$depart$de, SCENARIOS$bienetre$depart$vers),
         retenir = "Une corrélation entre deux termes d'erreur dit : « ces deux variables ont une cause commune que le modèle ne mesure pas ». Ici, c'est le stress des examens, absent des données."),
    list(texte = "Remplacez la corrélation d'erreurs par une flèche Sommeil → Humeur. Mémorisez les deux versions dans Comparer : que constatez-vous ?",
         test = function(ctx) paires_memo(ctx, function(a, b) {
           ka <- paste(a$edges$de, a$edges$vers); kb <- paste(b$edges$de, b$edges$vers)
           x <- if (nrow(a$covs) && !nrow(b$covs)) list(a, b) else if (nrow(b$covs) && !nrow(a$covs)) list(b, a) else NULL
           !is.null(x) && isTRUE(compare_modeles(a,b)$equivalent) }),
         retenir = "Flèche Sommeil → Humeur, flèche inverse ou erreurs corrélées : trois modèles équivalents, même χ², mêmes ddl. Les données ne distinguent pas un effet causal d'une cause commune cachée."),
    list(texte = "Mettez à la fois la flèche Sommeil → Humeur et la corrélation de leurs erreurs. Lisez le message d'identification.",
         test = function(ctx) length(ctx$bow) > 0 && isTRUE(ctx$non_ident),
         retenir = "Dans cette configuration précise, les restrictions ne permettent pas d'identifier tous les paramètres. D'autres modèles contenant un bow peuvent être identifiés grâce à des exclusions instrumentales : le motif seul ne permet pas de conclure."),
    m_vrai),
  syndicat = list(
    list(texte = "L'effet de l'âge sur le sentiment syndical est-il seulement indirect ? Mémorisez le modèle de l'auteur, ajoutez la flèche Âge → Sentiment syndical, mémorisez de nouveau, et comparez (onglet Comparer).",
         test = function(ctx) paire_fleche(ctx, "Age", "Sentiment", FALSE),
         retenir = "Le test ne met pas en évidence de dégradation lorsque la flèche directe est fixée à zéro. Cela ne prouve pas son absence; examinez l'intervalle de confiance et justifiez la restriction. Le modèle restreint décrit des voies indirectes via la déférence et le soutien au militantisme."),
    list(texte = "La flèche Déférence → Sentiment syndical est la plus faible du modèle. Mémorisez le modèle de l'auteur, retirez-la, mémorisez de nouveau et comparez.",
         test = function(ctx) paire_fleche(ctx, "Deference", "Sentiment", TRUE),
         retenir = "Le Δχ² est significatif : malgré son petit β, cette flèche est nécessaire. Un coefficient modeste n'est pas un coefficient nul ; le test des modèles emboîtés tranche."),
    list(texte = "Décochez Soutien au militantisme (une étude qui ne l'aurait pas mesuré) et gardez la flèche Déférence → Sentiment syndical. Comparez son β à celui du modèle complet.",
         test = function(ctx) "Support" %in% ctx$masques && a_fleche(ctx, "Deference", "Sentiment"),
         retenir = "Sans le médiateur, la flèche Déférence → Sentiment porte aussi l'effet qui passait par le soutien au militantisme : son β devient nettement plus fort. Un effet « direct » dépend des variables mesurées."),
    m_equivalents),
  keith = list(
    list(texte = "Dans le modèle de l'auteur, la flèche Motivation → Rendement est-elle utile ? Mémorisez le modèle, retirez cette flèche, mémorisez de nouveau et comparez.",
         test = function(ctx) paire_fleche(ctx, "Motivation", "Reussite", FALSE),
         retenir = "Le test ne met pas en évidence de dégradation sous cette restriction. Le modèle propose une association indirecte via les cours suivis; l'absence d'effet direct et l'interprétation causale ne sont pas établies par un test non significatif."),
    list(texte = "Décochez Cours suivis et gardez la flèche Motivation → Rendement. Que devient son β ?",
         test = function(ctx) "Cours" %in% ctx$masques && a_fleche(ctx, "Motivation", "Reussite"),
         retenir = "Sans le médiateur, la motivation semble avoir un effet direct sur le rendement : la flèche absorbe l'effet indirect qui passait par les cours suivis. C'est la leçon centrale de Keith : un effet direct n'a de sens que relativement aux variables du modèle."),
    list(texte = "Toutes variables mesurées, retirez du modèle de l'auteur la flèche Milieu familial → Rendement (β ≈ 0,07). Le modèle obtient-il CFI ≥ 0,95 et SRMR ≤ 0,08 ? Que dit le χ² ?",
         test = function(ctx) !length(ctx$masques) && bon_ajust(ctx) && nrow(ctx$e) == 9 && !a_fleche(ctx, "Famille", "Reussite"),
         retenir = "CFI et SRMR sont excellents, mais le χ² (environ 10 pour 1 ddl) rejette le modèle et le RMSEA dépasse 0,06 : avec N = 1 000, même un petit effet direct se détecte. Les indices d'ampleur et le test du χ² ne répondent pas à la même question. Notez aussi que l'effet total du milieu familial sur le rendement est grand et passe surtout par l'aptitude et les cours suivis (onglet Effets indirects)."),
    m_equivalents)
)
