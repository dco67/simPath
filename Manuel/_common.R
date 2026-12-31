# _common.R — chargé au début de chaque chapitre (execute-dir: project).
# Tous les nombres du manuel sont calculés ici avec le moteur de l'application
# simPath (copie conforme de global.R dans moteur/) : aucun résultat n'est
# recopié à la main. Les analyses de référence sont mises en cache dans
# _reference.rds; le cache est recalculé dès que le moteur, la version de lavaan
# ou REF_VERSION change.

suppressPackageStartupMessages({
  library(knitr)
  library(ggplot2)
})

knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE,
                      fig.align = "center", dev = if (requireNamespace("ragg", quietly=TRUE)) "ragg_png" else "png", dpi = 200,
                      fig.width = 7, fig.height = 3.8, out.width = "92%")
options(knitr.kable.NA = "—", OutDec = ".")

RACINE <- normalizePath(".")
MOTEUR_DIR <- file.path(RACINE, "moteur")

# ── Moteur de l'application ──────────────────────────────────────────────
if (!exists("moteur", inherits = FALSE) || !is.environment(moteur)) {
  moteur <- new.env(parent = globalenv())
  local({
    owd <- setwd(MOTEUR_DIR); on.exit(setwd(owd))
    suppressPackageStartupMessages(suppressWarnings(
      sys.source("global.R", envir = moteur, keep.source = FALSE)))
  })
}
M <- moteur
SC <- M$SCENARIOS

# ── Mise en forme à la française ─────────────────────────────────────────
NBSP <- " "   # espace fine insécable
v <- function(x, d = 2) {
  out <- ifelse(is.na(x), "—",
    formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = NBSP))
  out <- sub("^-(0,0*)$", "\\1", out)
  sub("^-", "−", out)
}
vs <- function(x, d = 2) ifelse(x > 0, paste0("+", v(x, d)), v(x, d))
ent <- function(x) formatC(round(x), format = "d", big.mark = NBSP)
pct <- function(x, d = 0) paste0(v(100 * x, d), " %")
vp <- function(p) ifelse(is.na(p), "—", ifelse(p < .001, "< 0,001", v(p, 3)))
pe <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "p < 0,001", paste("p =", v(p, 3))))
format_ic <- function(lo, hi, ok = TRUE, digits = 3) {
  stopifnot(length(lo) == length(hi), length(ok) %in% c(1L, length(lo)))
  if (!length(lo)) return(character())
  ok <- rep_len(ok, length(lo))
  ans <- sprintf("[%s ; %s]", v(lo, digits), v(hi, digits))
  ans[is.na(ok) | !ok | !is.finite(lo) | !is.finite(hi)] <- "—"
  stopifnot(length(ans) == length(lo))
  ans
}
tab <- function(df, digits = 2, ...) {
  al <- ifelse(vapply(df, is.numeric, logical(1)), "r", "l")
  df[] <- lapply(df, function(x) if (is.numeric(x) && !is.integer(x)) v(x, digits) else
    if (is.integer(x)) ent(x) else x)
  knitr::kable(df, align = al, row.names = FALSE, ...)
}
lib <- function(cle, v) SC[[cle]]$vars$libelle[match(v, SC[[cle]]$vars$nom)]
E <- function(de, vers) data.frame(de = de, vers = vers, stringsAsFactors = FALSE)
CV <- function(a, b) data.frame(a = a, b = b, stringsAsFactors = FALSE)
plus <- function(e, de, vers) rbind(e, E(de, vers))

# ── Une analyse « comme dans l'application » ─────────────────────────────
# Réglages par défaut de l'application : N = 400, graine 2026.
N0 <- 400; G0 <- 2026
PROFIL_MANUEL <- Sys.getenv("SIMPATH_MANUAL_PROFILE", "full")
stopifnot(PROFIL_MANUEL %in% c("full", "smoke"))
B_MANUEL <- if (PROFIL_MANUEL == "smoke") 50L else 1000L
R_MANUEL <- if (PROFIL_MANUEL == "smoke") 30L else 500L
analyse <- function(cle, edges, covs = NULL, n = N0, graine = G0, actives = NULL, mi_cov = !is.null(covs)) {
  d <- M$simuler_donnees(cle, n, graine)
  if (!is.null(actives)) { d <- d[, actives, drop = FALSE]; edges <- edges[edges$de %in% actives & edges$vers %in% actives, ] }
  r <- M$ajuster_chemins(d, edges, names(d), covs = covs, mi_cov = mi_cov)
  if (isTRUE(r$ok)) { r$cf <- M$coefs_fleches(r); r$cf <- r$cf[match(paste(edges$de, edges$vers), paste(r$cf$de, r$cf$vers)), ] }
  r$d <- d; r
}
beta <- function(r, de, vers) r$cf$beta[r$cf$de == de & r$cf$vers == vers]
pval <- function(r, de, vers) r$cf$p[r$cf$de == de & r$cf$vers == vers]
fm <- function(r, k) unname(r$fm[[k]])
chi <- function(r) sprintf("χ²(%d) = %s", as.integer(fm(r, "df")), v(fm(r, "chisq"), 1))
ajust <- function(r) sprintf("%s, %s ; CFI = %s ; RMSEA = %s ; SRMR = %s", chi(r),
  if (fm(r, "df") > 0) pe(fm(r, "pvalue")) else "p non calculable", v(fm(r, "cfi"), 3), v(fm(r, "rmsea"), 3), v(fm(r, "srmr"), 3))
mi_top <- function(r, k = 1) { m <- r$mi; m <- m[m$mi >= 1, ]; m[k, ] }

# ── Analyses de référence (cache) ────────────────────────────────────────
calculer_reference <- function() {
  R <- list()
  re <- SC$reussite; dep <- re$depart
  R$re_dep <- analyse("reussite", dep)
  R$re_plus <- analyse("reussite", plus(dep, "SSE", "Reussite"))
  R$re_vrai <- analyse("reussite", re$vrai[, 1:2])
  R$re_sat <- local({ v <- re$vars$nom; g <- expand.grid(i = 1:5, j = 1:5); g <- g[g$i < g$j, ]; analyse("reussite", E(v[g$i], v[g$j])) })
  R$re_dec <- M$decomposer_correlation(R$re_dep, "SSE", "Reussite")
  R$re_dec_plus <- M$decomposer_correlation(R$re_plus, "SSE", "Reussite")
  R$re_dec_eff <- M$decomposer_correlation(R$re_dep, "Effort", "Reussite")
  R$re_eff <- M$decomposer_effets(R$re_plus$d, plus(dep, "SSE", "Reussite"), B_boot = B_MANUEL, graine = G0)
  R$re_eq <- list(arc = R$re_dep, fl1 = analyse("reussite", plus(dep, "SSE", "Soutien")), fl2 = analyse("reussite", plus(dep, "Soutien", "SSE")))
  R$re_n <- lapply(c(`100` = 100, `400` = 400, `2000` = 2000), function(n) analyse("reussite", plus(dep, "SSE", "Reussite"), n = n))
  R$re_sans_effort <- analyse("reussite", dep, actives = setdiff(re$vars$nom, "Effort"))
  ## Formation : chaîne et médiation
  fo <- SC$formation
  R$fo_dep <- analyse("formation", fo$depart)
  R$fo_vrai <- analyse("formation", fo$vrai[, 1:2])
  R$fo_eff <- M$decomposer_effets(R$fo_vrai$d, fo$vrai[, 1:2], B_boot = B_MANUEL, graine = G0)
  R$fo_masque <- analyse("formation", E(c("Heures", "Attitude"), c("Attitude", "Comportement")), actives = c("Heures", "Attitude", "Comportement"))
  R$fo_inv <- analyse("formation", rbind(E("Connaissances", "Heures"), fo$depart[-1, ]))
  ## Plage : cause commune
  pl <- SC$plage
  R$pl_dep <- analyse("plage", pl$depart)
  R$pl_vrai <- analyse("plage", pl$vrai[, 1:2])
  R$pl_deux <- analyse("plage", E("Glaces", "Sauvetages"), actives = c("Glaces", "Sauvetages"))
  R$pl_sans_plage <- analyse("plage", E(c("Temperature", "Temperature"), c("Glaces", "Sauvetages")), actives = c("Temperature", "Glaces", "Sauvetages"))
  R$pl_chaine <- analyse("plage", E(c("Temperature", "Glaces"), c("Glaces", "Sauvetages")), actives = c("Temperature", "Glaces", "Sauvetages"))
  R$pl_r <- cor(M$simuler_donnees("plage", N0, G0))
  ## Travail : effet indirect négatif
  tr <- SC$travail
  R$tr_dep <- analyse("travail", tr$depart)
  R$tr_vrai <- analyse("travail", tr$vrai[, 1:2])
  R$tr_eff <- M$decomposer_effets(R$tr_vrai$d, tr$vrai[, 1:2], B_boot = B_MANUEL, graine = G0)
  ## Bien-être : erreurs corrélées
  be <- SC$bienetre
  R$be_dep <- analyse("bienetre", be$depart, mi_cov = TRUE)
  R$be_cov <- analyse("bienetre", be$depart, covs = CV("Sommeil", "Humeur"))
  R$be_fl <- analyse("bienetre", plus(be$depart, "Sommeil", "Humeur"))
  R$be_fl2 <- analyse("bienetre", plus(be$depart, "Humeur", "Sommeil"))
  R$be_bow <- analyse("bienetre", plus(be$depart, "Sommeil", "Humeur"), covs = CV("Sommeil", "Humeur"))
  R$be_dec <- M$decomposer_correlation(R$be_cov, "Sommeil", "Humeur")
  ## Réplications
  rp <- function(cle, e, n, vars = SC[[cle]]$vars$nom, covs = NULL, R = 500)
    M$repliquer(cle, e, vars, n, min(R, R_MANUEL), graine = G0, covs_u = covs, inference=FALSE)
  R$rep <- list(
    dep100 = rp("reussite", dep, 100), dep400 = rp("reussite", dep, 400),
    plus100 = rp("reussite", plus(dep, "SSE", "Reussite"), 100), plus400 = rp("reussite", plus(dep, "SSE", "Reussite"), 400),
    plus2000 = rp("reussite", plus(dep, "SSE", "Reussite"), 2000),
    vrai100 = rp("reussite", re$vrai[, 1:2], 100), vrai2000 = rp("reussite", re$vrai[, 1:2], 2000),
    plage400 = rp("plage", E("Glaces", "Sauvetages"), 400, c("Glaces", "Sauvetages")),
    plage2000 = rp("plage", E("Glaces", "Sauvetages"), 2000, c("Glaces", "Sauvetages")),
    be_cov400 = rp("bienetre", be$depart, 400, covs = CV("Sommeil", "Humeur"), R = 200),
    fo_dep400 = rp("formation", fo$depart, 400), fo_dep1500 = rp("formation", fo$depart, 1500),
    fo_vrai100 = rp("formation", fo$vrai[, 1:2], 100))
  R$puissance <- do.call(rbind, lapply(c(50, 100, 150, 200, 300, 400, 600, 800, 1200), function(n) {
    a <- rp("reussite", plus(dep, "SSE", "Reussite"), n, R = 300); b <- rp("reussite", dep, n, R = 300)
    data.frame(n = n, rej_plus = mean(a$u$pvalue < .05), rej_dep = mean(b$u$pvalue < .05), rej_vrai = mean(a$v$pvalue < .05))
  }))
  ## Corrigés (annexe B)
  tr <- SC$travail; pl <- SC$plage
  R$sol <- list(
    n50 = analyse("reussite", plus(dep, "SSE", "Reussite"), n = 50),
    effort_seul = analyse("reussite", E("Effort", "Reussite")),
    pl_plusT = analyse("plage", plus(pl$depart, "Temperature", "Sauvetages")),
    fo80 = local({ d <- M$simuler_donnees("formation", 80, G0); list(fit = M$ajuster_chemins(d, fo$vrai[, 1:2]),
      eff = M$decomposer_effets(d, fo$vrai[, 1:2], B_boot = B_MANUEL, graine = G0)) }),
    eq7 = list(arc = analyse("reussite", dep, graine = 7), fl = analyse("reussite", plus(dep, "SSE", "Soutien"), graine = 7)),
    chaine3 = analyse("formation", E(c("Heures", "Connaissances"), c("Connaissances", "Attitude")), actives = c("Heures", "Connaissances", "Attitude")),
    collision3 = analyse("formation", E(c("Heures", "Attitude"), c("Connaissances", "Connaissances")), actives = c("Heures", "Connaissances", "Attitude")),
    tr_sans_stress0 = analyse("travail", tr$vrai[, 1:2], actives = setdiff(tr$vars$nom, "Stress")),
    tr_sans_stress = analyse("travail", E(c("Charge", "Autonomie", "Epuisement", "Autonomie"), c("Epuisement", "Epuisement", "Quitter", "Quitter")),
                             actives = setdiff(tr$vars$nom, "Stress")),
    re_cov = analyse("reussite", dep, covs = CV("Motivation", "Reussite")),
    pl_inv = analyse("plage", E(c("Glaces", "Temperature", "Plage"), c("Temperature", "Plage", "Sauvetages"))))
  R$versions <- list(profil=PROFIL_MANUEL, B_boot=B_MANUEL, R_max=R_MANUEL, R = paste(R.version$major, R.version$minor, sep = "."),
                     lavaan = as.character(packageVersion("lavaan")), date = format(Sys.Date()))
  R
}

REF_VERSION <- "3.1-revision-20261202"
cle_reference <- function() {
  f <- list.files(MOTEUR_DIR, full.names = TRUE)
  paste(c(REF_VERSION, PROFIL_MANUEL, as.character(getRversion()),
    unname(tools::md5sum(sort(c(f, file.path(RACINE,"_common.R"))))),
    as.character(packageVersion("lavaan"))), collapse = "|")
}
if (!exists("REF", inherits = FALSE)) {
  cache <- file.path(RACINE, if (PROFIL_MANUEL == "full") "_reference.rds" else "_reference-smoke.rds")
  cle <- cle_reference()
  REF <- if (file.exists(cache)) tryCatch(readRDS(cache), error=function(e) NULL) else NULL
  if (is.null(REF) || !identical(attr(REF, "cle"), cle)) {
    REF <- calculer_reference(); attr(REF, "cle") <- cle; saveRDS(REF, cache)
  }
}

# ── Figures : palette commune (celle de l'application) ──────────────────
PAL <- c(bleu = "#2c7fb8", orange = "#d95f02", vert = "#1b9e77", violet = "#7b3fa0",
         rouge = "#c0392b", gris = "#8a949c", fonce = "#173d61")
theme_manuel <- function(base = 12) theme_minimal(base_size = base) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom", strip.text = element_text(face = "bold"))
lab_fr <- function(d = 1) function(x) v(x, d)


# Diagrammes exacts recalculés : ils remplacent les anciennes captures d'interface.
diagramme_simple <- function(edges, vars, labels=NULL, valeurs=NULL, covs=NULL, titre="") {
  if(is.null(labels)) labels<-setNames(vars,vars)
  if(is.null(names(labels))) names(labels)<-vars
  lev<-setNames(rep(0,length(vars)),vars)
  if(nrow(edges)) for(k in seq_along(vars)) for(j in seq_len(nrow(edges)))
    lev[edges$vers[j]]<-max(lev[edges$vers[j]],lev[edges$de[j]]+1)
  # Fonction réservée aux graphes acycliques du manuel.
  stopifnot(max(lev)<length(vars))
  y<-if(max(lev)>0) 1-lev/max(lev) else rep(.5,length(vars))
  x<-setNames(rep(.5,length(vars)),vars)
  for(l in unique(lev)) {
    v0 <- names(lev)[lev == l]
    x[v0] <- if (length(v0) == 1L) .5 else seq(.15, .85, length.out = length(v0))
  }
  names(y)<-vars
  plot.new();plot.window(xlim=c(0,1),ylim=c(-.12,1.18),xaxs="i",yaxs="i")
  if(nzchar(titre))title(main=titre,cex.main=1)
  if(!is.null(covs)&&nrow(covs))for(j in seq_len(nrow(covs))) {
    a<-covs$a[j];b<-covs$b[j]
    arrows(x[a],y[a]+.085,x[b],y[b]+.085,length=.07,code=3,col="#7b3fa0",lty=2)
  }
  if(nrow(edges))for(j in seq_len(nrow(edges))) {
    a<-edges$de[j];b<-edges$vers[j];dx<-x[b]-x[a];dy<-y[b]-y[a]
    if(abs(dx)<.02 && abs(lev[b]-lev[a])>1) {
      xx<-min(.92,x[a]+.29)
      segments(x[a]+.11,y[a],xx,y[a],col="#2c7fb8",lwd=1.7)
      segments(xx,y[a],xx,y[b],col="#2c7fb8",lwd=1.7)
      arrows(xx,y[b],x[b]+.11,y[b],length=.09,col="#2c7fb8",lwd=1.7)
      tx<-xx+.03;ty<-(y[a]+y[b])/2
    } else {
      t0<-min(if(abs(dx)>1e-12).11/abs(dx)else Inf,if(abs(dy)>1e-12).045/abs(dy)else Inf)
      arrows(x[a]+t0*dx,y[a]+t0*dy,x[b]-t0*dx,y[b]-t0*dy,length=.09,col="#2c7fb8",lwd=1.7)
      tx<-(x[a]+x[b])/2+.055;ty<-(y[a]+y[b])/2
    }
    if(!is.null(valeurs))text(tx,ty,valeurs[j],cex=.85,col="#173d61")
  }
  for(v0 in vars) {
    rect(x[v0]-.11,y[v0]-.045,x[v0]+.11,y[v0]+.045,col="#edf4f8",border="#173d61",lwd=1.2)
    text(x[v0],y[v0],labels[[v0]],cex=.9)
  }
  invisible(list(x=x,y=y))
}
