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
      moy = c(22, 1500, 800, 4), et = c(6, 600, 250, 2),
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
      "ouvrier et le sentiment favorable aux syndicats. Le modèle de l'auteur : l'âge",
      "réduit la déférence ; déférence et âge agissent sur le soutien au militantisme ;",
      "déférence, soutien et ancienneté agissent sur le sentiment syndical.",
      "Les données sont reconstituées à partir de la matrice de covariances publiée :",
      "vous retrouverez les résultats du livre."),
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
      "1 000 élèves du secondaire. Le milieu familial influence l'aptitude intellectuelle ;",
      "les deux influencent la motivation ; les trois influencent le nombre de cours",
      "théoriques suivis ; et les quatre influencent le rendement scolaire. Le modèle de",
      "l'auteur est saturé : la question n'est pas l'ajustement, mais la taille des effets",
      "directs et indirects. Les données sont reconstituées à partir de la matrice de",
      "corrélations publiée : vous retrouverez les résultats du livre."),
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
  f <- lavaan::sem(syn, sample.cov = S, sample.nobs = sc$publie$N, fixed.x = TRUE)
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
    # (empirical = TRUE), d'où des résultats identiques à ceux du livre.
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
    d[[j]] <- round(vj$moy + vj$et * d[[j]], 2)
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

ajuster_chemins <- function(d, edges, vars_tous = names(d), covs = NULL, mi_cov = FALSE) {
  if (!nrow(edges)) return(list(ok = FALSE, msg = "Le modèle ne contient aucune flèche."))
  vars <- vars_tous; covs <- covs_valides(covs, edges)
  if (ddl_modele(edges, vars, covs) < 0)
    return(list(ok = FALSE, msg = paste("Ce modèle a plus de paramètres à estimer que d'informations disponibles",
      "(degrés de liberté négatifs) : il n'est pas identifié. Retirez une corrélation d'erreurs ou une flèche.")))
  # Variables mises à l'échelle (écart-type 1) : les coefficients non
  # standardisés restent interprétables, l'estimation est plus stable.
  ds <- as.data.frame(scale(d[, vars, drop = FALSE]))
  syn <- paste(syntaxe_lavaan(edges, vars, covs), collapse = "\n")
  avert <- character(0)
  fit <- tryCatch(withCallingHandlers(
    lavaan::sem(syn, data = ds, fixed.x = TRUE, meanstructure = FALSE,
                auto.cov.y = FALSE),   # aucune covariance cachée : le modèle est exactement le diagramme
    warning = function(w) { avert <<- c(avert, conditionMessage(w)); invokeRestart("muffleWarning") }),
    error = function(e) e)
  if (inherits(fit, "error"))
    return(list(ok = FALSE, msg = paste("Estimation impossible :", conditionMessage(fit))))
  if (!lavaan::lavInspect(fit, "converged"))
    return(list(ok = FALSE, msg = "L'estimation n'a pas convergé."))
  pe <- lavaan::parameterEstimates(fit, standardized = TRUE)
  fm <- lavaan::fitMeasures(fit, c("chisq", "df", "pvalue", "cfi", "tli", "rmsea",
                                   "rmsea.ci.lower", "rmsea.ci.upper", "srmr", "aic", "bic", "npar"))
  r2 <- lavaan::lavInspect(fit, "rsquare")
  rc <- lavaan::residuals(fit, type = "cor")$cov
  mi <- tryCatch(lavaan::modindices(fit, sort. = TRUE), error = function(e) NULL)
  if (!is.null(mi) && nrow(mi)) {
    endo <- unique(edges$vers)
    # Flèches : seules celles qui gardent le modèle sans boucle sont proposées.
    # Corrélations d'erreurs : entre deux endogènes, en mode avancé seulement.
    garde_f <- mi$op == "~" & !mapply(function(l, r) cree_boucle(edges, r, l), mi$lhs, mi$rhs)
    garde_c <- mi_cov & mi$op == "~~" & mi$lhs != mi$rhs & mi$lhs %in% endo & mi$rhs %in% endo &
      !(cle_cov(data.frame(a = mi$lhs, b = mi$rhs)) %in% cle_cov(data.frame(a = edges$de, b = edges$vers)))   # pas de « bow »
    mi <- mi[(garde_f | garde_c) & mi$mi > 0, c("lhs", "op", "rhs", "mi", "sepc.all"), drop = FALSE]
  }
  # Identification : lavaan signale une matrice d'information singulière
  non_ident <- any(grepl("not be identified|singular|vcov|standard errors", avert, ignore.case = TRUE)) ||
    any(is.na(pe$se[pe$free > 0]))
  pe_err <- pe[pe$op == "~~" & pe$lhs %in% unique(edges$vers), ]
  # Résidus standardisés (z) : résidu divisé par son erreur-type (lavResiduals)
  rz <- tryCatch({ z <- unclass(lavaan::lavResiduals(fit, type = "cor.bentler")$cov.z); z[vars, vars] }, error = function(e) NULL)
  list(ok = TRUE, fit = fit, pe = pe, fm = fm, r2 = r2, rc = rc, rz = rz, mi = mi,
       vars = vars, edges = edges, covs = covs, n = nrow(ds), syntaxe = syn,
       non_ident = non_ident, arcs_bow = paires_arc(edges, covs),
       err_var = setNames(pe_err$std.all[pe_err$lhs == pe_err$rhs], pe_err$lhs[pe_err$lhs == pe_err$rhs]),
       err_cov = data.frame(a = pe_err$lhs[pe_err$lhs != pe_err$rhs], b = pe_err$rhs[pe_err$lhs != pe_err$rhs],
                            r = pe_err$std.all[pe_err$lhs != pe_err$rhs], p = pe_err$pvalue[pe_err$lhs != pe_err$rhs],
                            stringsAsFactors = FALSE),
       isoles = setdiff(vars, c(edges$de, edges$vers)))
}

# Coefficients standardisés des flèches (dans l'ordre de edges)
coefs_fleches <- function(res) {
  pe <- res$pe[res$pe$op == "~", ]
  out <- merge(res$edges, data.frame(de = pe$rhs, vers = pe$lhs, b = pe$est,
                                     se = pe$se, z = pe$z, p = pe$pvalue,
                                     beta = pe$std.all), sort = FALSE)
  out
}

# ── Effets directs, indirects, totaux (à partir des β standardisés) ─────
matrice_B <- function(edges, beta, vars) {
  B <- matrix(0, length(vars), length(vars), dimnames = list(vars, vars))
  for (i in seq_len(nrow(edges))) B[edges$vers[i], edges$de[i]] <- beta[i]   # B[effet, cause]
  B
}
effets_totaux <- function(B) solve(diag(nrow(B)) - B) - diag(nrow(B))

# β standardisés par MCO équation par équation : identiques au ML pour un
# modèle récursif sans covariances d'erreurs ; utilisé pour le bootstrap.
betas_mco <- function(R, edges) {
  beta <- numeric(nrow(edges))
  for (y in unique(edges$vers)) {
    i <- which(edges$vers == y); x <- edges$de[i]
    beta[i] <- solve(R[x, x, drop = FALSE], R[x, y])
  }
  beta
}

# Avec des erreurs corrélées, les MCO ne coïncident plus avec le ML : on
# réestime alors chaque échantillon bootstrap avec lavaan (plus lent).
betas_ml <- function(R, edges, covs, n) {
  v <- colnames(R)
  f <- suppressWarnings(lavaan::sem(paste(syntaxe_lavaan(edges, v, covs), collapse = "\n"),
         sample.cov = R, sample.nobs = n, fixed.x = TRUE, auto.cov.y = FALSE, se = "none", test = "none"))
  pe <- lavaan::standardizedSolution(f, se = FALSE)
  pe <- pe[pe$op == "~", ]
  pe$est.std[match(paste(edges$de, edges$vers), paste(pe$rhs, pe$lhs))]
}
decomposer_effets <- function(d, edges, B_boot = 500, graine = 1, covs = NULL) {
  vars <- unique(c(edges$de, edges$vers)); covs <- covs_valides(covs, edges)
  estim <- if (nrow(covs)) function(R) ajuste_ml(R, edges, vars, nrow(d), covs)$beta else function(R) betas_mco(R, edges)
  R <- cor(d[, vars])
  b0 <- estim(R)
  T0 <- effets_totaux(matrice_B(edges, b0, vars))
  B0 <- matrice_B(edges, b0, vars)
  paires <- which(T0 != 0, arr.ind = TRUE)
  if (!nrow(paires)) return(NULL)
  set.seed(graine)
  n <- nrow(d)
  boot <- replicate(B_boot, {
    Rb <- cor(d[sample.int(n, n, TRUE), vars])
    bb <- estim(Rb)
    Tb <- effets_totaux(matrice_B(edges, bb, vars)); Db <- matrice_B(edges, bb, vars)
    c(Tb[paires], Db[paires])
  })
  k <- nrow(paires)
  tot_b <- boot[1:k, , drop = FALSE]; dir_b <- boot[(k + 1):(2 * k), , drop = FALSE]
  ind_b <- tot_b - dir_b
  ic <- function(m) t(apply(m, 1, quantile, c(.025, .975)))
  data.frame(
    cause = colnames(T0)[paires[, 2]], effet = rownames(T0)[paires[, 1]],
    direct = B0[paires], indirect = T0[paires] - B0[paires], total = T0[paires],
    ind_lo = ic(ind_b)[, 1], ind_hi = ic(ind_b)[, 2],
    tot_lo = ic(tot_b)[, 1], tot_hi = ic(tot_b)[, 2],
    stringsAsFactors = FALSE)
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
  if (Tt[y, x] != 0 || B[y, x] != 0) { cause <- x; effet <- y }
  else if (Tt[x, y] != 0 || B[x, y] != 0) { cause <- y; effet <- x }
  else { cause <- x; effet <- y }
  direct <- B[effet, cause]; total <- Tt[effet, cause]
  list(cause = cause, effet = effet, r_obs = R[x, y], r_rep = Sig[x, y],
       direct = direct, indirect = total - direct,
       non_causal = Sig[x, y] - total, residu = R[x, y] - Sig[x, y])
}

# ── Comparaison de deux modèles emboîtés ─────────────────────────────────
emboites <- function(e1, e2, c1 = NULL, c2 = NULL) {
  k1 <- c(paste(e1$de, e1$vers), paste("cov", cle_cov(c1))); k2 <- c(paste(e2$de, e2$vers), paste("cov", cle_cov(c2)))
  if (all(k1 %in% k2) && length(k1) < length(k2)) return(1L)   # 1 ⊂ 2
  if (all(k2 %in% k1) && length(k2) < length(k1)) return(2L)
  0L
}

# ── Lecture graduée de l'ajustement ──────────────────────────────────────
lecture_ajustement <- function(fm) {
  if (fm[["df"]] == 0)
    return(list(niveau = "sature", texte = paste(
      "Modèle saturé (0 degré de liberté) : il reproduit exactement les",
      "corrélations observées. Son ajustement ne peut pas être testé ; seuls",
      "les coefficients et les R² sont informatifs.")))
  bon <- c(fm[["cfi"]] >= .95, fm[["rmsea"]] <= .06, fm[["srmr"]] <= .08)
  niveau <- if (all(bon)) "bon" else if (sum(bon) >= 2 && fm[["cfi"]] >= .90) "acceptable" else "mauvais"
  list(niveau = niveau, texte = switch(niveau,
    bon = "Les indices s'accordent : le modèle reproduit bien les corrélations observées.",
    acceptable = "Ajustement mitigé : certains indices sont satisfaisants, d'autres non. Regardez les résidus pour voir où le modèle échoue.",
    mauvais = "Le modèle reproduit mal les corrélations observées. Les résidus indiquent quelles paires sont en cause."))
}

fr <- function(x, d = 2) { x <- round(x, d) + 0; x[x == 0] <- 0; formatC(x, format = "f", digits = d, decimal.mark = ",") }
fp <- function(p) ifelse(p < .001, "<\u00a00,001", fr(p, 3))   # espace insécable : pas de coupure
fpe <- function(p) ifelse(p < .001, "<\u00a00,001", paste("=", fr(p, 3)))
# « de motivation », mais « d'effort » : élision devant voyelle
de_ <- function(x) { x <- tolower(x); ifelse(grepl("^[aeiouyéèêàâîôûh]", x), paste0("d'", x), paste("de", x)) }   # « p < 0,001 » ou « p = 0,042 »

# ── Ajustement rapide (forme fermée) pour les réplications ──────────────
# Modèle récursif, perturbations non corrélées, exogènes fixées (fixed.x) :
# l'estimateur ML coïncide avec les MCO équation par équation. On reconstruit
# la matrice impliquée et on calcule F_ML, le χ², le RMSEA et le CFI comme
# lavaan, sans optimisation itérative (des centaines de réplications en 1 s).
ajuste_rapide <- function(S, edges, vars, N) {
  S <- S[vars, vars]; p <- length(vars)
  endo <- unique(edges$vers); exo <- setdiff(unique(edges$de), endo)
  iso <- setdiff(vars, c(endo, exo)); k <- length(exo)
  B <- matrix(0, p, p, dimnames = list(vars, vars)); Psi <- B
  Psi[exo, exo] <- S[exo, exo]
  for (v in iso) Psi[v, v] <- S[v, v]
  for (y in endo) {
    x <- edges$de[edges$vers == y]
    b <- solve(S[x, x, drop = FALSE], S[x, y]); B[y, x] <- b
    Psi[y, y] <- S[y, y] - sum(S[y, x] * b)
  }
  A <- solve(diag(p) - B); Sig <- A %*% Psi %*% t(A); dimnames(Sig) <- list(vars, vars)
  Fml <- function(M) as.numeric(determinant(M)$modulus - determinant(S)$modulus) + sum(diag(S %*% solve(M))) - p
  chi <- max(0, N * Fml(Sig))
  df <- p * (p + 1) / 2 - k * (k + 1) / 2 - (nrow(edges) + length(endo) + length(iso))
  # modèle de base : indépendance, sauf entre exogènes (fixées)
  S0 <- diag(diag(S)); dimnames(S0) <- dimnames(S); S0[exo, exo] <- S[exo, exo]
  chi0 <- max(0, N * Fml(S0)); df0 <- p * (p + 1) / 2 - k * (k + 1) / 2 - (p - k)
  cfi <- if (df == 0) 1 else 1 - max(chi - df, 0) / max(chi0 - df0, chi - df, 1e-12)
  rmsea <- if (df == 0) 0 else sqrt(max(chi - df, 0) / (df * N))
  sdv <- sqrt(diag(Sig))
  beta <- B[cbind(edges$vers, edges$de)] * sdv[edges$de] / sdv[edges$vers]
  list(chisq = chi, df = df, pvalue = if (df > 0) pchisq(chi, df, lower.tail = FALSE) else NA,
       cfi = cfi, rmsea = rmsea, beta = beta)
}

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

# Même sortie qu'ajuste_rapide(), pour un modèle avec erreurs corrélées : le ML
# n'a plus de forme fermée ; on minimise F_ML directement (nlminb) à partir
# des estimations MCO. Quelques millisecondes par ajustement, contre ~40 ms
# pour lavaan : indispensable pour des centaines de réplications.
ajuste_ml <- function(S, edges, vars, N, covs) {
  S <- S[vars, vars]; p <- length(vars)
  endo <- unique(edges$vers); exo <- setdiff(unique(edges$de), endo)
  iso <- setdiff(vars, c(endo, exo)); k <- length(exo)
  ne <- nrow(edges); nn <- length(endo); nc <- nrow(covs)
  ld <- as.numeric(determinant(S)$modulus)
  construit <- function(th) {
    B <- matrix(0, p, p, dimnames = list(vars, vars)); B[cbind(edges$vers, edges$de)] <- th[seq_len(ne)]
    Psi <- B * 0; Psi[exo, exo] <- S[exo, exo]
    for (v in iso) Psi[v, v] <- S[v, v]
    ps <- exp(th[ne + seq_len(nn)]); Psi[cbind(endo, endo)] <- ps; names(ps) <- endo
    if (nc) { r <- tanh(th[ne + nn + seq_len(nc)])
      for (j in seq_len(nc)) Psi[covs$a[j], covs$b[j]] <- Psi[covs$b[j], covs$a[j]] <- r[j] * sqrt(ps[covs$a[j]] * ps[covs$b[j]]) }
    A <- solve(diag(p) - B); list(B = B, Sig = A %*% Psi %*% t(A))
  }
  Fml <- function(th) { M <- construit(th)$Sig
    dm <- determinant(M); if (dm$sign <= 0) return(1e10)
    as.numeric(dm$modulus) - ld + sum(diag(S %*% solve(M))) - p }
  # départ : MCO
  b0 <- numeric(ne); ps0 <- numeric(nn)
  for (i in seq_along(endo)) { y <- endo[i]; x <- edges$de[edges$vers == y]
    b <- solve(S[x, x, drop = FALSE], S[x, y]); b0[edges$vers == y] <- b; ps0[i] <- log(max(S[y, y] - sum(S[y, x] * b), 1e-4)) }
  o <- nlminb(c(b0, ps0, rep(0, nc)), Fml); o$value <- o$objective
  M <- construit(o$par); Sig <- M$Sig; dimnames(Sig) <- list(vars, vars)
  chi <- max(0, N * o$value)
  df <- ddl_modele(edges, vars, covs)
  S0 <- diag(diag(S)); dimnames(S0) <- dimnames(S); S0[exo, exo] <- S[exo, exo]
  chi0 <- max(0, N * (as.numeric(determinant(S0)$modulus) - ld + sum(diag(S %*% solve(S0))) - p))
  df0 <- p * (p + 1) / 2 - k * (k + 1) / 2 - (p - k)
  cfi <- if (df == 0) 1 else 1 - max(chi - df, 0) / max(chi0 - df0, chi - df, 1e-12)
  rmsea <- if (df == 0) 0 else sqrt(max(chi - df, 0) / (df * N))
  sdv <- sqrt(diag(Sig))
  beta <- M$B[cbind(edges$vers, edges$de)] * sdv[edges$de] / sdv[edges$vers]
  list(chisq = chi, df = df, pvalue = if (df > 0) pchisq(chi, df, lower.tail = FALSE) else NA,
       cfi = cfi, rmsea = rmsea, beta = beta)
}
ajuste_modele <- function(S, edges, vars, N, covs = NULL)
  if (is.null(covs) || !nrow(covs)) ajuste_rapide(S, edges, vars, N) else ajuste_ml(S, edges, vars, N, covs)

# ── Répliquer l'étude : R échantillons tirés du vrai modèle ─────────────
repliquer <- function(cle, edges_u, vars_u, n, R = 200, graine = 1, covs_u = NULL) {
  sc <- SCENARIOS[[cle]]; Sig <- cov_vraie(sc); vt <- sc$vars$nom
  ev <- sc$vrai[, c("de", "vers")]; cv <- vrai_cov(sc); covs_u <- covs_valides(covs_u, edges_u)
  set.seed(graine)
  u <- v <- matrix(NA_real_, R, 4, dimnames = list(NULL, c("chisq", "pvalue", "cfi", "rmsea")))
  be <- matrix(NA_real_, R, nrow(edges_u))
  for (r in seq_len(R)) {
    S <- cov(MASS::mvrnorm(n, rep(0, ncol(Sig)), Sig))
    a <- ajuste_modele(S, edges_u, vars_u, n, covs_u); b <- ajuste_modele(S, ev, vt, n, cv)
    u[r, ] <- c(a$chisq, a$pvalue, a$cfi, a$rmsea); v[r, ] <- c(b$chisq, b$pvalue, b$cfi, b$rmsea)
    be[r, ] <- a$beta
  }
  list(u = as.data.frame(u), v = as.data.frame(v), beta = be, edges = edges_u, n = n, R = R,
       df_u = ddl_modele(edges_u, vars_u, covs_u), df_v = ddl_modele(ev, vt, cv),
       vrai_beta = { k <- match(paste(edges_u$de, edges_u$vers), paste(sc$vrai$de, sc$vrai$vers)); ifelse(is.na(k), 0, sc$vrai$beta[k]) })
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
  texte = "Construisez deux modèles équivalents (même χ², mêmes ddl) et mémorisez-les dans l'onglet Comparer. Indice : la corrélation entre deux variables exogènes peut devenir une flèche, dans un sens ou dans l'autre.",
  test = function(ctx) paires_memo(ctx, function(a, b) !meme_modele(a$edges, b$edges, a$covs, b$covs) &&
           a$fm[["df"]] == b$fm[["df"]] && a$fm[["df"]] > 0 && abs(a$fm[["chisq"]] - b$fm[["chisq"]]) < 1e-6),
  retenir = "Même χ², mêmes degrés de liberté : les données ne disent pas dans quel sens va la flèche. Seuls la théorie et le plan de recherche (ordre temporel, expérience) peuvent trancher.")
m_emboite <- list(
  texte = "Ajoutez au modèle la flèche que proposent les indices de modification, mémorisez le modèle avant et après (onglet Comparer) et obtenez un Δχ² significatif.",
  test = function(ctx) paires_memo(ctx, function(a, b) {
    k1 <- c(paste(a$edges$de, a$edges$vers), cle_cov(a$covs)); k2 <- c(paste(b$edges$de, b$edges$vers), cle_cov(b$covs))
    emb <- (all(k1 %in% k2) && length(k2) == length(k1) + 1) || (all(k2 %in% k1) && length(k1) == length(k2) + 1)
    emb && pchisq(abs(a$fm[["chisq"]] - b$fm[["chisq"]]), 1, lower.tail = FALSE) < .05 }),
  retenir = "Le test du χ² de différence compare deux modèles emboîtés estimés sur les mêmes données : un Δχ² significatif pour 1 ddl dit que la flèche ajoutée améliore réellement l'ajustement.")
m_vrai <- list(
  texte = "Retrouvez exactement le modèle qui a généré les données, avec toutes les variables mesurées.",
  test = function(ctx) !length(ctx$masques) && meme_modele(ctx$e, ctx$vrai, ctx$covs, ctx$vrai_cov),
  retenir = "Vous l'avez retrouvé à partir des résidus, des indices de modification et de la théorie. Dans une vraie recherche, personne ne vous confirmerait que c'est le bon : un modèle bien ajusté reste une hypothèse.")

# Deux modèles mémorisés qui ne diffèrent que par la flèche de → vers ;
# signif = TRUE si le Δχ² doit être significatif, FALSE s'il ne doit pas l'être.
paire_fleche <- function(ctx, de, vers, signif) paires_memo(ctx, function(a, b) {
  ka <- paste(a$edges$de, a$edges$vers); kb <- paste(b$edges$de, b$edges$vers); f <- paste(de, vers)
  diff_ok <- setequal(union(setdiff(ka, kb), setdiff(kb, ka)), f) && setequal(cle_cov(a$covs), cle_cov(b$covs))
  diff_ok && (pchisq(abs(a$fm[["chisq"]] - b$fm[["chisq"]]), 1, lower.tail = FALSE) < .05) == signif })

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
           !is.null(x) && abs(a$fm[["chisq"]] - b$fm[["chisq"]]) < 1e-6 && a$fm[["df"]] == b$fm[["df"]] }),
         retenir = "Flèche Sommeil → Humeur, flèche inverse ou erreurs corrélées : trois modèles équivalents, même χ², mêmes ddl. Les données ne distinguent pas un effet causal d'une cause commune cachée."),
    list(texte = "Mettez à la fois la flèche Sommeil → Humeur et la corrélation de leurs erreurs. Lisez le message d'identification.",
         test = function(ctx) length(ctx$bow) > 0,
         retenir = "Une flèche et une corrélation d'erreurs entre les deux mêmes variables (« bow pattern ») demandent d'estimer deux choses à partir d'une seule corrélation : le modèle n'est pas identifié. Il faudrait une variable instrumentale."),
    m_vrai),
  syndicat = list(
    list(texte = "L'effet de l'âge sur le sentiment syndical est-il seulement indirect ? Mémorisez le modèle de l'auteur, ajoutez la flèche Âge → Sentiment syndical, mémorisez de nouveau, et comparez (onglet Comparer).",
         test = function(ctx) paire_fleche(ctx, "Age", "Sentiment", FALSE),
         retenir = "Le Δχ² n'est pas significatif : la flèche directe n'apporte rien. L'âge agit sur le sentiment syndical seulement en passant par la déférence et le soutien au militantisme (onglet Effets indirects)."),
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
         retenir = "Le Δχ² n'est pas significatif : la motivation n'a pratiquement pas d'effet direct sur le rendement. Son effet passe par les cours suivis : les élèves motivés choisissent des cours plus exigeants, qui augmentent leur rendement."),
    list(texte = "Décochez Cours suivis et gardez la flèche Motivation → Rendement. Que devient son β ?",
         test = function(ctx) "Cours" %in% ctx$masques && a_fleche(ctx, "Motivation", "Reussite"),
         retenir = "Sans le médiateur, la motivation semble avoir un effet direct sur le rendement : la flèche absorbe l'effet indirect qui passait par les cours suivis. C'est la leçon centrale de Keith : un effet direct n'a de sens que relativement aux variables du modèle."),
    list(texte = "Toutes variables mesurées, retirez du modèle de l'auteur la flèche Milieu familial → Rendement (β ≈ 0,07). Le modèle obtient-il CFI ≥ 0,95 et SRMR ≤ 0,08 ? Que dit le χ² ?",
         test = function(ctx) !length(ctx$masques) && bon_ajust(ctx) && nrow(ctx$e) == 9 && !a_fleche(ctx, "Famille", "Reussite"),
         retenir = "CFI et SRMR sont excellents, mais le χ² (environ 10 pour 1 ddl) rejette le modèle et le RMSEA dépasse 0,06 : avec N = 1 000, même un petit effet direct se détecte. Les indices d'ampleur et le test du χ² ne répondent pas à la même question. Notez aussi que l'effet total du milieu familial sur le rendement est grand et passe surtout par l'aptitude et les cours suivis (onglet Effets indirects)."),
    m_equivalents)
)
