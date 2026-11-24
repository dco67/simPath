# =============================================================================
#  simPath — Analyse des chemins sur variables observées
#  Construire un modèle en cliquant, l'estimer, l'interpréter, le comparer.
#  Aucune syntaxe : lavaan travaille en arrière-plan (voir global.R).
# =============================================================================

# Toujours recharger global.R : une session R déjà ouverte peut contenir une
# ancienne version des objets (SCENARIOS, MISSIONS…).
source("global.R", local = FALSE, encoding = "UTF-8")

MANUEL <- "https://dcstats.org/simPath/"

# ── Dessin du diagramme en SVG ───────────────────────────────────────────
LARG <- 180; HAUT <- 64
bord <- function(x1, y1, x2, y2, w = LARG, h = HAUT) {
  # point où le segment centre→centre quitte la boîte centrée en (x1, y1)
  dx <- x2 - x1; dy <- y2 - y1
  t <- min(if (dx != 0) (w / 2 + 4) / abs(dx) else Inf, if (dy != 0) (h / 2 + 4) / abs(dy) else Inf)
  c(x1 + t * dx, y1 + t * dy)
}

# Libellé sur deux lignes s'il est long (coupure à l'espace la plus centrale)
lignes_libelle <- function(txt, max = 17) {
  if (nchar(txt) <= max) return(txt)
  esp <- gregexpr(" ", txt)[[1]]
  if (esp[1] < 0) return(txt)
  k <- esp[which.min(abs(esp - nchar(txt) / 2))]
  c(substr(txt, 1, k - 1), substr(txt, k + 1, nchar(txt)))
}

# masques : variables non mesurées (boîtes fantômes, non cliquables)
# hl      : surlignage d'une paire (liste issue de chemins_paire())
# rexo    : matrice de corrélations observées, pour étiqueter les arcs entre exogènes
# ── Termes d'erreur : position automatique de chaque cercle ─────────────
# On essaie huit emplacements autour de la boîte et on garde celui qui est le
# plus loin des autres boîtes et des flèches (et qui reste dans le cadre).
R_ERR <- 22
dist_seg <- function(px, py, x1, y1, x2, y2) {
  dx <- x2 - x1; dy <- y2 - y1; l2 <- dx^2 + dy^2
  t <- if (l2 == 0) 0 else max(0, min(1, ((px - x1) * dx + (py - y1) * dy) / l2))
  sqrt((px - x1 - t * dx)^2 + (py - y1 - t * dy)^2)
}
dist_boite <- function(px, py, bx, by) {
  dx <- max(abs(px - bx) - LARG / 2, 0); dy <- max(abs(py - by) - HAUT / 2, 0); sqrt(dx^2 + dy^2)
}
places_erreurs <- function(vars, edges, endo, hauteur) {
  pos <- setNames(lapply(seq_len(nrow(vars)), function(i) c(vars$x[i], vars$y[i])), vars$nom)
  cand <- list(c(0, -(HAUT / 2 + 40)), c(0, HAUT / 2 + 40), c(LARG / 2 + 40, 0), c(-(LARG / 2 + 40), 0),
               c(LARG / 2 + 18, -(HAUT / 2 + 24)), c(-(LARG / 2 + 18), -(HAUT / 2 + 24)),
               c(LARG / 2 + 18, HAUT / 2 + 24), c(-(LARG / 2 + 18), HAUT / 2 + 24))
  bonus <- c(4, 2, 3, 0, 1, 0, 0, 0)
  out <- list()
  for (v in endo) {
    o <- pos[[v]]; best <- NULL; sc <- -Inf
    for (k in seq_along(cand)) {
      c0 <- o + cand[[k]]
      if (c0[1] < -60 + R_ERR + 6 || c0[1] > 1000 - R_ERR - 6 || c0[2] < R_ERR + 4 || c0[2] > hauteur - R_ERR - 4) next
      d <- Inf
      for (w in setdiff(names(pos), v)) d <- min(d, dist_boite(c0[1], c0[2], pos[[w]][1], pos[[w]][2]))
      for (i in seq_len(nrow(edges))) { a <- pos[[edges$de[i]]]; b <- pos[[edges$vers[i]]]
        d <- min(d, dist_seg(c0[1], c0[2], a[1], a[2], b[1], b[2])) }
      for (u in names(out)) d <- min(d, sqrt(sum((out[[u]] - c0)^2)) - R_ERR)
      s0 <- min(d, 120) + bonus[k]
      if (s0 > sc) { sc <- s0; best <- c0 }
    }
    out[[v]] <- if (is.null(best)) o + cand[[1]] else best
  }
  out
}

# erreurs : variances d'erreur nommées (NA = non estimées) ; NULL = ne pas dessiner
# covs    : corrélations entre erreurs (a, b, et r si estimées)
# cov_vrai: statut de chaque corrélation d'erreurs (vue « La vérité »)
svg_diagramme <- function(vars, edges, coefs = NULL, r2 = NULL, exo_cor = TRUE,
                          interactif = TRUE, vrai = NULL, hauteur = 460,
                          masques = character(0), hl = NULL, rexo = NULL,
                          erreurs = NULL, covs = NULL, cov_vrai = NULL, clic_err = FALSE) {
  # Identifiants de marqueurs propres à chaque SVG : plusieurs diagrammes
  # coexistent dans la page, et une référence à un SVG masqué n'est pas rendue.
  uid <- paste0("m", sample.int(1e9, 1))
  pos <- setNames(lapply(seq_len(nrow(vars)), function(i) c(vars$x[i], vars$y[i])), vars$nom)
  el <- character(0)
  # Corrélations entre variables exogènes (fixées aux valeurs observées)
  exo <- setdiff(unique(edges$de), edges$vers)
  if (exo_cor && length(exo) >= 2) {
    for (i in 1:(length(exo) - 1)) for (j in (i + 1):length(exo)) {
      a <- pos[[exo[i]]]; b <- pos[[exo[j]]]
      cx <- min(a[1], b[1]) - LARG / 2 - 70; cy <- (a[2] + b[2]) / 2
      p1 <- c(a[1] - LARG / 2, a[2]); p2 <- c(b[1] - LARG / 2, b[2])
      ka <- paste(sort(c(exo[i], exo[j])), collapse = "~")
      cl <- if (is.null(hl)) "" else if (ka %in% hl$arcs) " hl-nc" else " dim"
      el <- c(el, sprintf('<path d="M%.0f,%.0f Q%.0f,%.0f %.0f,%.0f" class="pcor%s" marker-start="url(#%s2)" marker-end="url(#%s)"/>',
                          p1[1], p1[2], cx, cy, p2[1], p2[2], cl, uid, uid))
      if (!is.null(rexo) && all(c(exo[i], exo[j]) %in% rownames(rexo)))
        el <- c(el, sprintf('<text x="%.0f" y="%.0f" class="pcoef pcorlab%s">r = %s</text>', (p1[1] + 2 * cx + p2[1]) / 4 - 6,
                            (p1[2] + 2 * cy + p2[2]) / 4, sub("hl-nc", "", cl), fr(rexo[exo[i], exo[j]])))
    }
  }
  # Flèches
  for (i in seq_len(nrow(edges))) {
    a <- pos[[edges$de[i]]]; b <- pos[[edges$vers[i]]]
    p1 <- bord(a[1], a[2], b[1], b[2]); p2 <- bord(b[1], b[2], a[1], a[2])
    lab <- ""; classe <- "parrow"; larg <- 2.2
    if (!is.null(coefs)) {
      k <- which(coefs$de == edges$de[i] & coefs$vers == edges$vers[i])
      if (length(k)) {
        bv <- coefs$val[k]; sig <- isTRUE(coefs$p[k] < .05)
        larg <- 1.5 + 5 * min(abs(bv), 1)
        classe <- paste(classe, if (bv < 0) "neg" else "pos", if (!sig) "ns" else "")
        lab <- sprintf('<text x="%.0f" y="%.0f" class="pcoef">%s%s</text>',
                       (p1[1] + p2[1]) / 2, (p1[2] + p2[2]) / 2 - 8, fr(bv), if (sig) "" else " (ns)")
      }
    }
    if (!is.null(vrai)) classe <- paste(classe, vrai[i])
    if (!is.null(hl)) {
      ke <- paste(edges$de[i], edges$vers[i], sep = ">")
      classe <- paste(classe, if (ke %in% hl$dir) "hl-dir" else if (ke %in% hl$ind) "hl-ind" else if (ke %in% hl$nc) "hl-nc" else "dim")
      if (!ke %in% c(hl$dir, hl$ind, hl$nc)) lab <- sub('class="pcoef"', 'class="pcoef dim"', lab, fixed = TRUE)
    }
    el <- c(el, sprintf('<line x1="%.0f" y1="%.0f" x2="%.0f" y2="%.0f" class="%s" style="stroke-width:%.1f" marker-end="url(#%s)"/>',
                        p1[1], p1[2], p2[1], p2[2], classe, larg, uid))
    if (interactif)
      el <- c(el, sprintf('<line x1="%.0f" y1="%.0f" x2="%.0f" y2="%.0f" class="parrow-hit" data-de="%s" data-vers="%s"><title>Cliquer pour retirer la flèche %s → %s</title></line>',
                          p1[1], p1[2], p2[1], p2[2], edges$de[i], edges$vers[i], edges$de[i], edges$vers[i]))
    el <- c(el, lab)
  }
  # Termes d'erreur et leurs corrélations
  endo <- unique(edges$vers)
  if (!is.null(covs) && nrow(covs)) endo <- unique(c(endo, covs$a, covs$b))
  if ((!is.null(erreurs) || (!is.null(covs) && nrow(covs))) && length(endo)) {
    pe <- places_erreurs(vars, edges, endo, hauteur)
    centre <- c(500, hauteur / 2)
    if (!is.null(covs)) for (k in seq_len(nrow(covs))) {
      a <- pe[[covs$a[k]]]; b <- pe[[covs$b[k]]]; if (is.null(a) || is.null(b)) next
      m <- (a + b) / 2; dv <- b - a; nrm <- c(-dv[2], dv[1]) / max(sqrt(sum(dv^2)), 1)
      if (sum(nrm * (m - centre)) < 0) nrm <- -nrm
      cpt <- m + nrm * max(45, .3 * sqrt(sum(dv^2)))
      u1 <- (cpt - a) / sqrt(sum((cpt - a)^2)); u2 <- (cpt - b) / sqrt(sum((cpt - b)^2))
      p1 <- a + u1 * (R_ERR + 2); p2 <- b + u2 * (R_ERR + 2)
      ka <- paste0("e:", paste(sort(c(covs$a[k], covs$b[k])), collapse = "~"))
      cl <- paste0(if (!is.null(cov_vrai)) paste0(" ", cov_vrai[k]) else "",
                   if (!is.null(hl)) (if (ka %in% hl$arcs) " hl-nc" else " dim") else "")
      d <- sprintf("M%.0f,%.0f Q%.0f,%.0f %.0f,%.0f", p1[1], p1[2], cpt[1], cpt[2], p2[1], p2[2])
      el <- c(el, sprintf('<path d="%s" class="pcov%s" marker-start="url(#%s2)" marker-end="url(#%s2)"/>', d, cl, uid, uid))
      if (clic_err) el <- c(el, sprintf('<path d="%s" class="pcov-hit" data-a="%s" data-b="%s"><title>Cliquer pour retirer cette corrélation d\'erreurs</title></path>',
                                        d, covs$a[k], covs$b[k]))
      if (!is.null(covs$r) && !is.na(covs$r[k])) {
        lp <- (p1 + 2 * cpt + p2) / 4
        el <- c(el, sprintf('<text x="%.0f" y="%.0f" class="pcoef pcovlab%s">r = %s%s</text>', lp[1], lp[2],
                            if (!is.null(hl) && !ka %in% hl$arcs) " dim" else "", fr(covs$r[k]),
                            if (!is.null(covs$p) && !is.na(covs$p[k]) && covs$p[k] >= .05) " (ns)" else ""))
      }
    }
    for (v in endo) {
      cc <- pe[[v]]; b <- pos[[v]]
      p2 <- bord(b[1], b[2], cc[1], cc[2]); u <- (p2 - cc) / sqrt(sum((p2 - cc)^2)); p1 <- cc + u * R_ERR
      val <- if (!is.null(erreurs) && v %in% names(erreurs) && !is.na(erreurs[[v]])) fr(erreurs[[v]]) else "e"
      cl <- if (!is.null(hl)) " dim" else ""
      el <- c(el, sprintf('<line x1="%.0f" y1="%.0f" x2="%.0f" y2="%.0f" class="perr-fl%s" marker-end="url(#%s)"/>', p1[1], p1[2], p2[1], p2[2], cl, uid),
              sprintf('<g class="perr%s%s" data-var="%s"><circle cx="%.0f" cy="%.0f" r="%d"/><text x="%.0f" y="%.0f" class="perr-txt">%s</text><title>Terme d\'erreur de %s%s</title></g>',
                      if (clic_err) " clic-err" else "", cl, v, cc[1], cc[2], R_ERR, cc[1], cc[2] + 5, val,
                      vars$libelle[vars$nom == v], if (val != "e") " : variance non expliquée (1 − R²)" else ""))
    }
  }
  # Boîtes
  for (i in seq_len(nrow(vars))) {
    v <- vars$nom[i]; x <- vars$x[i]; y <- vars$y[i]
    r2t <- if (!is.null(r2) && v %in% names(r2)) sprintf('<text x="%.0f" y="%.0f" class="pr2">R² = %s</text>', x, y + 22, fr(r2[[v]])) else ""
    lg <- lignes_libelle(vars$libelle[i]); y0 <- y + (if (nzchar(r2t)) -4 else 6) - 10 * (length(lg) - 1)
    if (length(lg) == 2 && nzchar(r2t)) { y0 <- y - 14; r2t <- sub(sprintf('y="%.0f"', y + 22), sprintf('y="%.0f"', y + 27), r2t, fixed = TRUE) }
    txt <- paste(sprintf('<tspan x="%.0f" dy="%s">%s</tspan>', x, c("0", rep("20", length(lg) - 1)), lg), collapse = "")
    fantome <- v %in% masques
    if (fantome) { r2t <- sprintf('<text x="%.0f" y="%.0f" class="pr2 ghost">(non mesurée)</text>', x, y + 27)
                   if (length(lg) == 1) y0 <- y - 4 else y0 <- y - 14 }
    cls <- paste0(if (interactif && !fantome) " clic" else "", if (fantome) " ghost" else "",
                  if (!is.null(hl) && v %in% hl$noeuds) " hl-node" else "")
    el <- c(el, sprintf('<g class="pnode%s" data-var="%s"><rect x="%.0f" y="%.0f" width="%d" height="%d" rx="8"/><text x="%.0f" y="%.0f" class="plab">%s</text>%s</g>',
                        cls, v, x - LARG / 2, y - HAUT / 2, LARG, HAUT, x, y0, txt, r2t))
  }
  HTML(sprintf(
    '<svg viewBox="-60 0 1060 %d" class="pdiag" xmlns="http://www.w3.org/2000/svg">
     <defs><marker id="%s" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="#34495e"/></marker>
     <marker id="%s2" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="#8a949c"/></marker></defs>
     %s</svg>', hauteur, uid, uid, paste(el, collapse = "\n")))
}

CSS <- "
.pdiag {width:100%; height:auto; background:#fbfcfd; border:1px solid #e3e8ee; border-radius:8px;}
.pnode rect {fill:#eaf2fb; stroke:#2c7fb8; stroke-width:2;}
.pnode.clic {cursor:pointer;}
.pnode.clic:hover rect {fill:#d6e8f7;}
.pnode.sel rect {fill:#fde9d9; stroke:#d95f02; stroke-width:4;}
.plab {font-size:19px; font-weight:600; text-anchor:middle; fill:#173d61; pointer-events:none;}
.pr2 {font-size:15px; text-anchor:middle; fill:#1b9e77; pointer-events:none;}
.parrow {stroke:#34495e;}
.parrow.pos {stroke:#2c7fb8;} .parrow.neg {stroke:#c0392b;}
.parrow.ns {stroke-dasharray:7 5; opacity:.65;}
.parrow.juste {stroke:#1b9e77;} .parrow.superflue {stroke:#d95f02; stroke-dasharray:7 5;}
.parrow.manquante {stroke:#c0392b; stroke-dasharray:3 4;}
.parrow-hit {stroke:transparent; stroke-width:18; cursor:pointer;}
.parrow-hit:hover {stroke:rgba(192,57,43,.18);}
.perr circle {fill:#ffffff; stroke:#6b7a88; stroke-width:1.8;}
.perr-txt {font-size:14px; text-anchor:middle; fill:#45596b; pointer-events:none;}
.perr-fl {stroke:#6b7a88; stroke-width:2;}
.perr.clic-err {cursor:pointer;} .perr.clic-err circle {stroke:#7b3fa0; stroke-width:2.4;}
.perr.clic-err:hover circle {fill:#f3eaf8;} .perr.sel circle {fill:#e8d5f2; stroke:#7b3fa0; stroke-width:4;}
.perr.dim, .perr-fl.dim {opacity:.25;}
.pcov {fill:none; stroke:#7b3fa0; stroke-width:2.4;}
.pcov.dim {opacity:.15;} .pcov.hl-nc {stroke:#e08214; stroke-width:3.5;}
.pcov.juste {stroke:#1b9e77;} .pcov.superflue {stroke:#d95f02; stroke-dasharray:7 5;} .pcov.manquante {stroke:#c0392b; stroke-dasharray:3 4;}
.pcov-hit {fill:none; stroke:transparent; stroke-width:16; cursor:pointer;} .pcov-hit:hover {stroke:rgba(192,57,43,.18);}
.pcovlab {font-size:15px; fill:#7b3fa0;}
.pcor {fill:none; stroke:#8a949c; stroke-width:1.6; stroke-dasharray:5 4;}
.pcoef {font-size:17px; font-weight:700; text-anchor:middle; fill:#173d61; paint-order:stroke; stroke:#fbfcfd; stroke-width:5px;}
.aide-clic {font-size:1rem; color:#45596b;}
.verdict-bon {border-left:5px solid #1b9e77; background:#eef8f4; padding:.7rem 1rem; border-radius:6px;}
.verdict-acceptable {border-left:5px solid #e6a100; background:#fdf6e3; padding:.7rem 1rem; border-radius:6px;}
.verdict-mauvais {border-left:5px solid #c0392b; background:#fbeeee; padding:.7rem 1rem; border-radius:6px;}
.verdict-sature {border-left:5px solid #8a949c; background:#f3f5f7; padding:.7rem 1rem; border-radius:6px;}
.bslib-card .card-body {flex-grow:0;}
table.table-sm td, table.table-sm th {padding:.35rem .6rem;}
.pnode.ghost rect {fill:#f4f5f6; stroke:#b3bac1; stroke-dasharray:6 4;}
.pnode.ghost .plab {fill:#9aa3ab;} .pr2.ghost {fill:#9aa3ab; font-style:italic;}
.pnode.hl-node rect {fill:#fff4d6; stroke:#173d61; stroke-width:4;}
.parrow.dim, .pcor.dim, .pcoef.dim {opacity:.15;}
.parrow.hl-dir {stroke:#14532d !important; stroke-dasharray:none !important; opacity:1;}
.parrow.hl-ind {stroke:#1b9e77 !important; stroke-dasharray:none !important; opacity:1;}
.parrow.hl-nc {stroke:#e08214 !important; stroke-dasharray:none !important; opacity:1;}
.pcor.hl-nc {stroke:#e08214; stroke-width:3.5; stroke-dasharray:none;}
.pcorlab {font-size:15px; fill:#6b747c;}
.leg-hl span {font-weight:600; margin-right:1rem;}
.mission {display:flex; gap:.7rem; align-items:flex-start; padding:.55rem 0; border-bottom:1px solid #eef1f4;}
.mission .puce {flex:0 0 2rem; height:2rem; border-radius:50%; background:#e7ebef; color:#45596b; font-weight:700;
                display:flex; align-items:center; justify-content:center;}
.mission.ok .puce {background:#1b9e77; color:#fff;}
.mission .retenir {margin-top:.35rem; background:#eef8f4; border-left:4px solid #1b9e77; padding:.4rem .7rem; border-radius:4px; font-size:.97rem;}
.histo td, .histo th {padding:.25rem .5rem; font-size:.97rem;}
.histo tr.dernier td {font-weight:700; background:#f3f8fc;}
.restab {border-collapse:separate; border-spacing:3px; margin:.3rem auto;}
.restab td.rescell {width:110px; height:58px; text-align:center; font-size:1.1rem; cursor:pointer; border-radius:4px;}
.restab td.rescell:hover {outline:3px solid #173d61;}
.rapport-tab {width:auto; margin-bottom:1rem;} .rapport-tab th, .rapport-tab td {padding:.25rem .6rem;}
.restab td.resdiag {background:#eef1f4; border-radius:4px;}
.restab td.resz {font-style:italic;}
.restab th.rlab {text-align:right; padding-right:.6rem; font-weight:500; font-size:.95rem;}
.restab th.clab {text-align:center; font-weight:500; font-size:.9rem; padding-top:.3rem; max-width:110px;}
#res_onglets.nav-tabs .nav-link, #carte_res .nav-tabs .nav-link {padding:.45rem .8rem;}
.alert-warning {background:#fdf6e3; color:#5c4400; border:1px solid #e6c46a;}
.navbar .nav-link.active, .navbar .nav-link:focus {color:#fff !important; font-weight:600;}
"

JS <- "
$(document).on('click', '.pnode.clic', function() {
  var v = $(this).attr('data-var');
  if (!window.pSel) { window.pSel = v; $(this).addClass('sel'); }
  else if (window.pSel === v) { window.pSel = null; $('.pnode').removeClass('sel'); }
  else { Shiny.setInputValue('fleche_clic', {de: window.pSel, vers: v, n: Math.random()}, {priority: 'event'});
         window.pSel = null; $('.pnode').removeClass('sel'); }
});
Shiny.addCustomMessageHandler('defiler', function(id) {
  var el = document.getElementById(id); if (el) el.scrollIntoView({behavior: 'smooth', block: 'start'});
});
$(document).on('click', '.perr.clic-err', function(ev) {
  ev.stopPropagation();
  var v = $(this).attr('data-var');
  if (!window.eSel) { window.eSel = v; $(this).addClass('sel'); }
  else if (window.eSel === v) { window.eSel = null; $('.perr').removeClass('sel'); }
  else { Shiny.setInputValue('cov_clic', {a: window.eSel, b: v, n: Math.random()}, {priority: 'event'});
         window.eSel = null; $('.perr').removeClass('sel'); }
});
$(document).on('click', '.pcov-hit', function() {
  Shiny.setInputValue('cov_suppr', {a: $(this).attr('data-a'), b: $(this).attr('data-b'), n: Math.random()}, {priority: 'event'});
});
$(document).on('click', '.rescell', function() {
  Shiny.setInputValue('res_paire', {a: $(this).attr('data-a'), b: $(this).attr('data-b'), n: Math.random()}, {priority: 'event'});
});
$(document).on('click', '.parrow-hit', function() {
  Shiny.setInputValue('fleche_suppr', {de: $(this).attr('data-de'), vers: $(this).attr('data-vers'), n: Math.random()}, {priority: 'event'});
});
"

lien_manuel <- function() tags$a(href = MANUEL, target = "_blank", class = "small", "Manuel")

# ── Interface ────────────────────────────────────────────────────────────
PUB_JS <- paste0("'", names(SCENARIOS)[sapply(names(SCENARIOS), est_publie)], "'", collapse = ",")
ui <- page_navbar(
  title = "simPath — l'analyse des chemins",
  id = "nav", fillable = FALSE,
  theme = bs_theme(version = 5, bootswatch = "flatly", "font-size-base" = "1.0625rem"),
  header = tags$head(tags$style(HTML(CSS)), tags$script(HTML(JS))),

  nav_panel("Introduction",
    div(style = "max-width:1050px;margin:0 auto;padding:1rem;",
      h3("Qu'est-ce que l'analyse des chemins ?"),
      p("Une analyse des chemins (", em("path analysis"), ") représente, par des flèches,
         des hypothèses sur la façon dont des variables ", strong("observées"), " s'influencent :
         une flèche A → B dit « A a un effet direct sur B, les autres causes de B étant
         tenues constantes ». L'ensemble des flèches forme un ", strong("modèle"), ". Ce modèle
         implique certaines corrélations entre les variables ; on le juge en comparant ces
         corrélations ", em("reproduites"), " aux corrélations ", em("observées"), "."),
      h4("Comment travailler"),
      tags$ol(
        tags$li("Choisissez un ", strong("scénario"), " dans ", strong("Construire et évaluer"),
                ". Lisez son histoire : elle fixe les questions de recherche."),
        tags$li("Modifiez le modèle à la souris : cliquez sur une variable (la ", em("cause"),
                "), puis sur une autre (l'", em("effet"), ") pour ajouter une flèche. Cliquez
                sur une flèche pour la retirer. Le modèle est réestimé aussitôt."),
        tags$li("Lisez les coefficients, les R², l'ajustement et surtout les ", strong("résidus"),
                " : ils montrent quelles corrélations le modèle reproduit mal."),
        tags$li("Chaque variable qui reçoit une flèche a son ", strong("terme d'erreur"), " (petit cercle) :
                 tout ce qui l'influence sans figurer dans le modèle ; sa variance vaut 1 − R². En ",
                strong("mode avancé"), ", on peut corréler deux erreurs pour représenter une cause commune
                 non mesurée (scénario « Sommeil et humeur »)."),
        tags$li("Relevez les ", strong("missions"), " proposées sous le diagramme : chacune
                 conduit à une idée clé de l'analyse des chemins."),
        tags$li("Mémorisez plusieurs versions dans ", strong("Comparer"), ", calculez les effets
                 indirects, refaites l'étude des centaines de fois dans ", strong("Répliquer l'étude"),
                ", puis seulement à la fin, consultez ", strong("La vérité"), " : les
                 données sont simulées, on sait donc quel modèle les a produites."),
        tags$li("Deux scénarios reprennent des ", strong("études publiées"), " (Schumacker et Lomax ; Keith) :
                 les données reproduisent exactement la matrice du livre, vous retrouvez donc ses résultats.
                 Aucune vérité n'y est connue : ", strong("La vérité"), " y devient le modèle de l'auteur.")),
      h4("Trois règles du jeu"),
      tags$ul(
        tags$li("Le modèle reste ", strong("récursif"), " : pas de boucle (A → B → A). L'application
                 refuse une flèche qui en créerait une."),
        tags$li("Toutes les variables mesurées font partie du modèle. Une variable sans flèche
                 est supposée non corrélée aux autres : l'oublier coûte en ajustement. Pour simuler
                 une étude qui n'aurait pas mesuré une variable, décochez-la dans ",
                em("Variables mesurées"), "."),
        tags$li("Les variables exogènes (qui ne reçoivent aucune flèche) sont laissées libres de
                 covarier : arc gris pointillé.")),
      div(class = "alert alert-info", "Un bon ajustement ne prouve pas la causalité : des modèles
          différents peuvent reproduire exactement les mêmes corrélations (onglet ",
          strong("Comparer"), ").")
    )),

  nav_panel("Construire et évaluer", value = "construire",
    layout_sidebar(fillable = FALSE,
      sidebar = sidebar(width = 330,
        selectInput("scen", "Scénario", setNames(names(SCENARIOS), sapply(SCENARIOS, `[[`, "titre"))),
        conditionalPanel(sprintf("[%s].indexOf(input.scen) < 0", PUB_JS),
          sliderInput("n", "Taille de l'échantillon", 50, 2000, 400, 50, sep = " "),
          numericInput("graine", "Graine", 2026, 1, 99999),
          actionButton("regen", "Générer de nouvelles données", icon = icon("dice"), class = "btn-outline-primary w-100")),
        conditionalPanel(sprintf("[%s].indexOf(input.scen) >= 0", PUB_JS), uiOutput("info_publie")),
        hr(),
        strong("Modifier le modèle"),
        div(class = "d-grid gap-2 mt-2",
          actionButton("m_depart", "Modèle de départ du scénario", class = "btn-sm btn-outline-primary"),
          actionButton("m_sature", "Modèle saturé (toutes les flèches)", class = "btn-sm btn-outline-primary"),
          actionButton("m_vide", "Effacer toutes les flèches", class = "btn-sm btn-outline-primary"),
          actionButton("annuler", "Annuler la dernière modification", icon = icon("rotate-left"), class = "btn-sm btn-outline-secondary")),
        tags$details(class = "mt-3", tags$summary("Ajouter une flèche sans la souris"),
          uiOutput("ui_ajout"), uiOutput("ui_cov")),
        div(class = "mt-3 p-2", style = "background:#f6f0fa;border-radius:6px;",
          checkboxInput("avance", strong("Mode avancé : corréler des erreurs"), FALSE),
          p(class = "small mb-0", "Cliquez un cercle d'erreur (variables qui reçoivent une flèche), puis un autre :
            un arc violet relie les deux erreurs. Recliquez l'arc pour le retirer.")),
        hr(),
        uiOutput("ui_mesurees"),
        p(class = "small text-muted", "Décochez une variable pour simuler une étude qui ne l'aurait pas mesurée."),
        hr(),
        radioButtons("aff", "Coefficients affichés", c("Standardisés (β)" = "std", "Non standardisés (b)" = "brut")),
        checkboxInput("aff_r2", "Afficher les R²", TRUE),
        checkboxInput("aff_err", "Afficher les termes d'erreur", TRUE),
        lien_manuel()
      ),
      card(card_header(textOutput("titre_scen", inline = TRUE)),
           uiOutput("histoire"),
           uiOutput("diagramme"),
           div(class = "aide-clic", icon("hand-pointer"),
               " Cliquez une variable (cause), puis une autre (effet) pour ajouter la flèche ; recliquez une flèche pour la retirer. Cliquer B après A quand A → B existe déjà retire la flèche ; B → A l'inverse.")),
      # Résultats regroupés en onglets, juste sous le diagramme : on voit
      # l'effet d'une modification sans faire défiler la page.
      div(id = "carte_res", navset_card_tab(id = "res_onglets", selected = "ajust",
        nav_panel("Données", value = "donnees",
          p(class = "small text-muted", "Le point de départ : ce que le modèle doit reproduire. Seules les variables mesurées sont affichées."),
          layout_columns(col_widths = c(7, 5),
            div(strong("Corrélations observées"), tableOutput("cor_obs")),
            div(strong("Statistiques descriptives"), tableOutput("desc")))),
        nav_panel("Ajustement et coefficients", value = "ajust",
          layout_columns(col_widths = c(5, 7),
            div(h5("Ajustement global"), uiOutput("ajustement")),
            div(h5("Coefficients"), tableOutput("coefs"), uiOutput("lect_coefs")))),
        nav_panel("Résidus et pistes", value = "residus",
          layout_columns(col_widths = c(7, 5),
            div(h5("Résidus"), uiOutput("residus"),
                p(class = "small text-muted", icon("hand-pointer"), " Cliquez une case pour décomposer cette corrélation (onglet Décomposition)."),
                uiOutput("lect_residus")),
            div(h5("Pistes d'amélioration (indices de modification)"), tableOutput("mi"), uiOutput("lect_mi")))),
        nav_panel("Décomposition", value = "decomposer",
          layout_columns(col_widths = c(3, 3, 6),
            uiOutput("ui_dec_x"), uiOutput("ui_dec_y"), div()),
          div(style = "max-width:980px", uiOutput("dec_diag"),
              p(class = "leg-hl mt-1", span(style = "color:#14532d", "— effet direct"),
                span(style = "color:#1b9e77", "— effets indirects"),
                span(style = "color:#e08214", "— chemins non causaux (causes communes, corrélations entre exogènes ou entre erreurs)"))),
          uiOutput("decompo")),
        nav_panel(uiOutput("titre_missions", inline = TRUE), value = "missions", uiOutput("missions")),
        nav_panel("Historique", value = "historique", uiOutput("historique"))
      ))
    )),

  nav_panel("Effets indirects", value = "effets",
    layout_sidebar(fillable = FALSE,
      sidebar = sidebar(width = 300,
        p("Un effet ", strong("indirect"), " passe par une ou plusieurs variables intermédiaires :
           c'est le produit des coefficients le long du chemin. L'effet ", strong("total"), " est
           la somme du direct et des indirects."),
        sliderInput("nboot", "Rééchantillonnages bootstrap", 200, 2000, 1000, 100, sep = " "),
        actionButton("go_eff", "Calculer les effets", class = "btn-primary w-100"),
        p(class = "small text-muted mt-2", "Intervalles à 95 % par bootstrap percentile.
          Calculés sur le modèle actuellement affiché dans Construire et évaluer.")),
      card(card_header("Effets standardisés : direct, indirect, total"),
           p(class = "small text-muted", "Cliquez une ligne pour voir ses chemins dans le diagramme."),
           DTOutput("tab_eff")),
      card(card_header(textOutput("titre_eff_diag", inline = TRUE)),
           uiOutput("eff_diag"),
           p(class = "small leg-hl mt-1", span(style = "color:#14532d", "— effet direct"),
             span(style = "color:#1b9e77", "— chemins indirects"))),
      card(card_header("Lecture"), uiOutput("lect_eff"))
    )),

  nav_panel("Comparer", value = "comparer",
    layout_sidebar(fillable = FALSE,
      sidebar = sidebar(width = 300,
        textInput("nom_mod", "Nom du modèle actuel", "Modèle A"),
        actionButton("memo", "Mémoriser le modèle actuel", icon = icon("bookmark"), class = "btn-primary w-100"),
        actionButton("vider_memo", "Vider la liste", class = "btn-sm btn-outline-secondary w-100 mt-2"),
        hr(),
        uiOutput("ui_cmp"),
        p(class = "small text-muted", "Le test de différence du χ² n'a de sens que pour deux modèles
          emboîtés (l'un obtenu de l'autre en retirant des flèches), estimés sur les mêmes données.")),
      card(card_header("Modèles mémorisés"), tableOutput("tab_memo"), uiOutput("lect_memo")),
      card(card_header("Comparaison de deux modèles"), uiOutput("cmp_res"),
           layout_columns(col_widths = c(6, 6), uiOutput("cmp_d1"), uiOutput("cmp_d2"))),
      card(card_header("Modèles équivalents : une leçon de prudence"),
           p("Dans le scénario courant, inversez une flèche entre deux variables sans autre lien
              (par exemple la première flèche d'une chaîne, quand elle part d'une variable exogène vers
              une variable qui n'a pas d'autre cause), ou remplacez la corrélation entre deux variables
              exogènes par une flèche, dans un sens puis dans l'autre. Mémorisez les versions et
              comparez-les. Si leurs χ² et leurs degrés de liberté sont identiques, les deux
              modèles sont ", strong("équivalents"), " : les données ne peuvent pas les
              départager. Seuls la théorie, le plan de recherche (ordre temporel, expérience)
              ou d'autres données le peuvent."))
    )),

  nav_panel("Répliquer l'étude", value = "repliquer",
    layout_sidebar(fillable = FALSE,
      sidebar = sidebar(width = 320,
        uiOutput("rep_intro"),
        sliderInput("rep_n", "Taille de chaque échantillon", 50, 2000, 400, 50, sep = " "),
        radioButtons("rep_R", "Nombre de réplications", c("100" = 100, "200" = 200, "500" = 500), 200, inline = TRUE),
        actionButton("go_rep", "Lancer les réplications", icon = icon("repeat"), class = "btn-primary w-100"),
        p(class = "small text-muted mt-2", "Essayez votre modèle de départ avec N = 100, puis avec N = 2 000.
          Faites de même avec une variable décochée.")),
      card(card_header("Combien de fois chaque modèle est-il jugé acceptable ?"), uiOutput("rep_tab")),
      card(card_header("Les coefficients de votre modèle d'une réplication à l'autre"),
           plotOutput("rep_plot", height = "auto"), uiOutput("rep_lect"))
    )),

  nav_panel("La vérité", value = "verite",
    div(style = "max-width:1100px;margin:0 auto;padding:1rem;",
      div(class = "alert alert-warning", "Consultez cet onglet seulement après avoir choisi votre modèle :
          dans une vraie recherche, cette réponse n'existe pas."),
      uiOutput("banniere_pub"),
      checkboxInput("montrer_vrai", "Montrer le modèle qui a généré les données", FALSE),
      conditionalPanel("input.montrer_vrai",
        card(card_header(textOutput("titre_vrai", inline = TRUE)),
             uiOutput("diag_vrai"),
             uiOutput("leg_vrai"),
             tableOutput("tab_vrai"), uiOutput("lect_vrai")))
    )),

  nav_panel("Rapport", value = "rapport",
    div(style = "max-width:1000px;margin:0 auto;padding:1rem;",
      downloadButton("dl_rapport", "Télécharger le rapport (HTML)"),
      hr(), uiOutput("rapport")))
)

# ── Serveur ──────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  # Liens profonds depuis le manuel : ?onglet=construire&scen=plage&avance=1
  observe({
    q <- parseQueryString(session$clientData$url_search)
    if (!is.null(q$scen) && q$scen %in% names(SCENARIOS)) updateSelectInput(session, "scen", selected = q$scen)
    if (identical(q$avance, "1")) updateCheckboxInput(session, "avance", value = TRUE)
    if (!is.null(q$onglet)) nav_select("nav", q$onglet)
  }) |> bindEvent(session$clientData$url_search, once = TRUE)

  sc <- reactive(SCENARIOS[[input$scen]])
  pub <- reactive(!is.null(sc()$publie))
  # Étude publiée : « vrai modèle » = modèle de l'auteur
  VM <- function(x) {
    if (!pub()) return(x)
    rep <- c("Votre modèle est le vrai modèle" = "Votre modèle est le modèle de l'auteur",
             "du vrai modèle" = "du modèle de l'auteur", "au vrai modèle" = "au modèle de l'auteur",
             "le vrai modèle" = "le modèle de l'auteur", "Le vrai modèle" = "Le modèle de l'auteur",
             "Vrai modèle" = "Modèle de l'auteur", "vrai β" = "β de l'auteur", "β vrai" = "β de l'auteur",
             "puisqu'il est juste" = "puisque les réplications le supposent juste",
             ">vrai modèle<" = ">modèle de l'auteur<")
    for (k in names(rep)) x <- gsub(k, rep[[k]], x, fixed = TRUE)
    x
  }
  VMh <- function(tg) HTML(VM(as.character(tg)))
  output$info_publie <- renderUI({ req(pub())
    div(class = "small", style = "background:#eef4fa;border-radius:6px;padding:.6rem .8rem;",
        strong("Étude publiée"), br(), sprintf("N = %d, données reconstituées à partir de la matrice publiée.", sc()$publie$N),
        br(), em(sc()$publie$source)) })
  output$banniere_pub <- renderUI({ req(pub())
    div(class = "alert alert-info", strong("Étude publiée : "), "aucune vérité n'est connue. Cet onglet compare votre modèle au ",
        strong("modèle de l'auteur"), ", estimé sur les données de l'étude. C'est une hypothèse publiée, pas la réalité.") })
  observeEvent(input$scen, if (pub()) updateSliderInput(session, "rep_n", value = max(50, round(sc()$publie$N / 50) * 50)))
  observeEvent(input$scen, updateCheckboxInput(session, "montrer_vrai",
    label = if (pub()) "Montrer le modèle de l'auteur" else "Montrer le modèle qui a généré les données"))
  output$titre_vrai <- renderText(VM("Votre modèle comparé au vrai modèle"))
  output$leg_vrai <- renderUI(VMh(p(class = "small", span(style = "color:#1b9e77;font-weight:600", "Vert : flèche présente dans les deux. "),
               span(style = "color:#d95f02;font-weight:600", "Orange tireté : flèche superflue (absente du vrai modèle). "),
               span(style = "color:#c0392b;font-weight:600", "Rouge pointillé : flèche manquante."))))
  output$rep_intro <- renderUI(tagList(
    if (pub()) div(class = "alert alert-info small", strong("Étude publiée : "), "les réplications supposent que le modèle de l'auteur est juste et tirent de nouveaux échantillons de ce modèle."),
    VMh(p("Une étude n'est qu'un échantillon. Ici, on refait la même étude des centaines de fois :
           chaque réplication tire un nouvel échantillon du ", strong("vrai modèle"), " et y ajuste
           ", strong("votre modèle"), " (celui de Construire et évaluer) et le vrai modèle."))))
  donnees <- reactive({ input$regen; simuler_donnees(input$scen, input$n, isolate(input$graine)) })
  edges <- reactiveVal(SCENARIOS[[1]]$depart)
  memo <- reactiveVal(list())
  vide <- data.frame(de = character(0), vers = character(0), stringsAsFactors = FALSE)

  # ── Variables mesurées (décocher = étude qui ne l'a pas mesurée) ──
  output$ui_mesurees <- renderUI(checkboxGroupInput("mesurees", "Variables mesurées dans l'étude",
    setNames(sc()$vars$nom, sc()$vars$libelle), sc()$vars$nom))
  mes_prec <- reactiveVal(NULL)
  observeEvent(input$mesurees, ignoreNULL = FALSE, priority = 10, {
    m <- input$mesurees; prec <- mes_prec()
    if (length(m) >= 2) {
      if (!is.null(prec) && all(c(m, prec) %in% sc()$vars$nom)) {
        moins <- setdiff(prec, m); plus <- setdiff(m, prec)
        if (length(moins)) etiquette(paste("Non mesurée :", paste(lib(moins), collapse = ", ")))
        else if (length(plus)) etiquette(paste("Mesurée de nouveau :", paste(lib(plus), collapse = ", ")))
      }
      mes_prec(m); return()
    }
    if (!is.null(mes_prec())) {
      showNotification("Gardez au moins deux variables mesurées.", type = "warning", duration = 4)
      updateCheckboxGroupInput(session, "mesurees", selected = mes_prec())
    }
  })
  actives <- reactive({
    m <- input$mesurees; v <- sc()$vars$nom
    if (length(m) < 2 || !all(m %in% v)) v else v[v %in% m]
  })
  masques <- reactive(setdiff(sc()$vars$nom, actives()))
  edges_eff <- reactive({ e <- edges(); a <- actives(); e[e$de %in% a & e$vers %in% a, , drop = FALSE] })
  covs <- reactiveVal(COV_VIDE)
  covs_eff <- reactive(covs_valides(covs(), edges_eff()))
  donnees_eff <- reactive({ d <- donnees(); d[, intersect(names(d), actives()), drop = FALSE] })
  cle_donnees <- reactive(if (pub()) paste(input$scen, "publie", paste(actives(), collapse = ","))
                          else paste(input$scen, input$n, input$graine, input$regen, paste(actives(), collapse = ",")))
  fc <- function(a, b) paste(lib(a), "↔", lib(b))

  # ── Modifications du modèle : pile d'annulation et étiquette pour l'historique ──
  pile <- reactiveVal(list())
  etiquette <- reactiveVal("Modèle de départ")
  journal <- reactiveVal(NULL)
  lib <- function(v) sc()$vars$libelle[match(v, sc()$vars$nom)]
  fl <- function(de, vers) paste(lib(de), "→", lib(vers))
  set_edges <- function(nouv, label, nc = covs()) {
    e <- edges(); rownames(nouv) <- NULL; rownames(nc) <- NULL
    if (meme_modele(nouv, e, nc, covs())) return(invisible())
    p <- pile(); p[[length(p) + 1]] <- list(e = e, c = covs()); if (length(p) > 30) p <- p[-1]; pile(p)
    etiquette(label); edges(nouv); covs(nc)
  }

  observeEvent(input$scen, { edges(sc()$depart); covs(COV_VIDE); memo(list()); pile(list()); journal(NULL); derniere_cle(""); etiquette("Modèle de départ") })
  observeEvent(input$m_depart, set_edges(sc()$depart, "Modèle de départ", COV_VIDE))
  observeEvent(input$m_vide, set_edges(vide, "Toutes les flèches effacées", COV_VIDE))
  observeEvent(input$m_sature, {
    v <- actives()
    g <- expand.grid(i = seq_along(v), j = seq_along(v)); g <- g[g$i < g$j, ]
    set_edges(data.frame(de = v[g$i], vers = v[g$j], stringsAsFactors = FALSE), "Modèle saturé", COV_VIDE)
  })
  observeEvent(list(input$n, input$graine, input$regen), ignoreInit = TRUE, priority = 10,
               if (!pub()) etiquette(sprintf("Nouvelles données (N = %d)", as.integer(input$n))))
  observeEvent(input$annuler, {
    p <- pile()
    if (!length(p)) { showNotification("Rien à annuler.", duration = 3); return() }
    etiquette("Annulation"); edges(p[[length(p)]]$e); covs(p[[length(p)]]$c); pile(p[-length(p)])
  })
  # ── Corrélations d'erreurs (mode avancé) ──
  observeEvent(input$avance, ignoreInit = TRUE, {
    if (!isTRUE(input$avance) && nrow(covs())) set_edges(edges(), "Mode avancé désactivé : erreurs non corrélées", COV_VIDE)
  })
  basculer_cov <- function(a, b) {
    cv <- covs()
    k <- cle_cov(data.frame(a = a, b = b))
    if (k %in% cle_cov(cv)) { set_edges(edges(), paste("−", fc(a, b)), cv[cle_cov(cv) != k, , drop = FALSE]); return() }
    nc <- rbind(cv, data.frame(a = a, b = b, stringsAsFactors = FALSE))
    if (ddl_modele(edges_eff(), actives(), covs_valides(nc, edges_eff())) < 0) {
      showNotification("Impossible : le modèle aurait plus de paramètres que d'informations (degrés de liberté négatifs).",
                       type = "warning", duration = 6); return()
    }
    set_edges(edges(), paste("+", fc(a, b)), nc)
  }
  observeEvent(input$cov_clic, { req(isTRUE(input$avance)); basculer_cov(input$cov_clic$a, input$cov_clic$b) })
  observeEvent(input$cov_suppr, {
    a <- input$cov_suppr$a; b <- input$cov_suppr$b; cv <- covs(); k <- cle_cov(data.frame(a = a, b = b))
    set_edges(edges(), paste("−", fc(a, b)), cv[cle_cov(cv) != k, , drop = FALSE])
  })
  output$ui_cov <- renderUI({
    req(isTRUE(input$avance)); en <- unique(edges_eff()$vers)
    if (length(en) < 2) return(p(class = "small text-muted", "Il faut au moins deux variables qui reçoivent une flèche."))
    v <- setNames(en, lib(en))
    tagList(selectInput("cv_a", "Erreur de", v), selectInput("cv_b", "et erreur de", v, v[2]),
            actionButton("cv_go", "Corréler / retirer", class = "btn-sm btn-outline-primary w-100"))
  })
  observeEvent(input$cv_go, { req(input$cv_a != input$cv_b); basculer_cov(input$cv_a, input$cv_b) })

  basculer <- function(de, vers) {
    e <- edges()
    if (any(e$de == de & e$vers == vers)) { set_edges(e[!(e$de == de & e$vers == vers), ], paste("−", fl(de, vers))); return() }
    inverse <- e$de == vers & e$vers == de
    e2 <- e[!inverse, ]
    if (cree_boucle(e2, de, vers)) {
      showNotification(sprintf("La flèche %s → %s créerait une boucle : le modèle doit rester récursif.", de, vers),
                       type = "warning", duration = 6); return()
    }
    if (any(inverse)) showNotification(sprintf("Flèche inversée : %s → %s.", de, vers), duration = 4)
    set_edges(rbind(e2, data.frame(de = de, vers = vers, stringsAsFactors = FALSE)),
              paste(if (any(inverse)) "⇄" else "+", fl(de, vers)))
  }
  observeEvent(input$fleche_clic, basculer(input$fleche_clic$de, input$fleche_clic$vers))
  observeEvent(input$fleche_suppr, {
    e <- edges(); d <- input$fleche_suppr$de; v <- input$fleche_suppr$vers
    set_edges(e[!(e$de == d & e$vers == v), ], paste("−", fl(d, v)))
  })
  output$ui_ajout <- renderUI({
    v <- setNames(actives(), lib(actives()))
    tagList(selectInput("aj_de", "De (cause)", v), selectInput("aj_vers", "Vers (effet)", v, v[2]),
            actionButton("aj_go", "Ajouter / retirer", class = "btn-sm btn-outline-primary w-100"))
  })
  observeEvent(input$aj_go, basculer(input$aj_de, input$aj_vers))

  res <- reactive({
    validate(need(nrow(edges_eff()) > 0, "Ajoutez au moins une flèche : cliquez une variable, puis une autre."))
    ajuster_chemins(donnees_eff(), edges_eff(), actives(), covs = covs_eff(), mi_cov = isTRUE(input$avance))
  })
  res2 <- reactive({ req(nrow(edges_eff()) > 0); res() })   # sorties secondaires : silencieuses si modèle vide
  coefs <- reactive({ r <- res2(); req(r$ok); coefs_fleches(r) })
  res_ou_null <- reactive(tryCatch({ r <- res(); if (isTRUE(r$ok)) r else NULL }, error = function(e) NULL))

  # ── Historique : une ligne par modèle estimé ──
  derniere_cle <- reactiveVal("")
  observeEvent(list(edges_eff(), covs_eff(), donnees_eff()), {
    e <- edges_eff(); cle <- paste(c(sort(paste(e$de, e$vers)), sort(cle_cov(covs_eff())), cle_donnees()), collapse = "|")
    if (cle == derniere_cle()) return()
    derniere_cle(cle)
    r <- res_ou_null(); j <- journal()
    ligne <- data.frame(quoi = etiquette(), cle = cle_donnees(), chisq = if (is.null(r)) NA else r$fm[["chisq"]],
                        df = if (is.null(r)) NA else r$fm[["df"]], cfi = if (is.null(r)) NA else r$fm[["cfi"]],
                        stringsAsFactors = FALSE)
    journal(rbind(j, ligne)); etiquette("Données ou variables mesurées modifiées")
  })
  output$historique <- renderUI({
    j <- journal(); req(j)
    j$dchi <- c(NA, diff(j$chisq)); j$dchi[c(FALSE, j$cle[-1] != j$cle[-nrow(j)])] <- NA   # Δχ² seulement sur les mêmes données
    j <- tail(j, 8); j <- j[nrow(j):1, ]
    lignes <- lapply(seq_len(nrow(j)), function(i) tags$tr(class = if (i == 1) "dernier" else NULL,
      tags$td(j$quoi[i]),
      tags$td(if (is.na(j$chisq[i])) "—" else sprintf("%s (%d)", fr(j$chisq[i], 1), as.integer(j$df[i]))),
      tags$td(if (is.na(j$dchi[i])) "" else sprintf("%s%s", if (j$dchi[i] > 0) "+" else "", fr(j$dchi[i], 1))),
      tags$td(if (is.na(j$cfi[i])) "—" else fr(j$cfi[i], 3))))
    tagList(tags$table(class = "table histo",
      tags$thead(tags$tr(tags$th("Modification"), tags$th("χ² (ddl)"), tags$th("Δχ²"), tags$th("CFI"))),
      tags$tbody(lignes)),
      p(class = "small text-muted", "La ligne en gras est le modèle actuel. Un Δχ² négatif : l'ajustement s'améliore (Δχ² absent quand les données ou les variables mesurées ont changé). ",
        "Le bouton « Annuler la dernière modification » revient en arrière."))
  })

  # ── Missions ──
  reussies <- reactiveVal(list())
  ctx_mission <- reactive({
    r <- res_ou_null()
    list(e = edges_eff(), fm = if (is.null(r)) NULL else r$fm, masques = masques(), memo = memo(),
         isoles = if (is.null(r)) character(0) else r$isoles, vrai = sc()$vrai[, c("de", "vers")],
         covs = covs_eff(), vrai_cov = vrai_cov(sc()), bow = paires_arc(edges_eff(), covs_eff()))
  })
  observe({
    ms <- MISSIONS[[input$scen]]; ctx <- ctx_mission()
    ok <- vapply(ms, function(m) isTRUE(tryCatch(m$test(ctx), error = function(e) FALSE)), logical(1))
    rr <- isolate(reussies()); avant <- rr[[input$scen]]; if (is.null(avant)) avant <- rep(FALSE, length(ms))
    neuf <- ok & !avant
    if (any(neuf)) {
      showNotification(sprintf("Mission %s réussie !", paste(which(neuf), collapse = ", ")), type = "message", duration = 5)
      rr[[input$scen]] <- avant | ok; reussies(rr)
    }
  })
  output$titre_missions <- renderUI({
    n <- sum(reussies()[[input$scen]]); tot <- length(MISSIONS[[input$scen]])
    span("Missions ", span(class = "badge bg-secondary", sprintf("%d / %d", n, tot)))
  })
  output$missions <- renderUI({
    ms <- MISSIONS[[input$scen]]; ok <- reussies()[[input$scen]]; if (is.null(ok)) ok <- rep(FALSE, length(ms))
    tagList(lapply(seq_along(ms), function(i) div(class = paste("mission", if (ok[i]) "ok"),
      div(class = "puce", if (ok[i]) icon("check") else i),
      div(ms[[i]]$texte, if (ok[i]) div(class = "retenir", strong("À retenir : "), ms[[i]]$retenir)))),
      p(class = "small text-muted mt-2", "Une mission réussie le reste, même si vous modifiez ensuite le modèle."))
  })

  output$titre_scen <- renderText(sc()$titre)
  output$histoire <- renderUI(p(class = "mb-2", sc()$histoire))

  # Termes d'erreur à dessiner : variances standardisées si le modèle est estimé
  erreurs_aff <- function(r, forcer = FALSE) {
    en <- unique(edges_eff()$vers)
    if (!(isTRUE(input$aff_err) || isTRUE(input$avance) || forcer) || !length(en)) return(NULL)
    if (is.null(r)) setNames(rep(NA_real_, length(en)), en) else r$err_var[en]
  }
  covs_aff <- function(r) {
    cv <- covs_eff(); if (!nrow(cv)) return(NULL)
    if (!is.null(r) && nrow(r$err_cov)) {
      k <- match(cle_cov(cv), cle_cov(r$err_cov)); cv$r <- r$err_cov$r[k]; cv$p <- r$err_cov$p[k]
    }
    cv
  }
  coefs_aff <- function(cf, std = TRUE) data.frame(de = cf$de, vers = cf$vers, val = if (std) cf$beta else cf$b, p = cf$p)
  output$diagramme <- renderUI({
    e <- edges_eff(); co <- NULL; r2 <- NULL
    r <- res_ou_null()
    if (!is.null(r)) {
      co <- coefs_aff(coefs(), input$aff == "std")
      if (input$aff_r2) r2 <- r$r2
    }
    svg_diagramme(sc()$vars, e, co, r2, masques = masques(), rexo = cor(donnees_eff()),
                  erreurs = erreurs_aff(r), covs = covs_aff(r), clic_err = isTRUE(input$avance))
  })

  output$ajustement <- renderUI({
    r <- res()
    if (!r$ok) return(div(class = "alert alert-danger", r$msg))
    fm <- r$fm; lec <- lecture_ajustement(fm)
    tagList(
      tags$table(class = "table table-sm",
        tags$tr(tags$td("χ² (ddl)"), tags$td(sprintf("%s (%d)", fr(fm[["chisq"]]), as.integer(fm[["df"]])))),
        tags$tr(tags$td("p"), tags$td(if (fm[["df"]] > 0) fp(fm[["pvalue"]]) else "—")),
        tags$tr(tags$td("CFI"), tags$td(fr(fm[["cfi"]], 3), span(class = "text-muted small", " (≥ 0,95)"))),
        tags$tr(tags$td("RMSEA [IC 90 %]"), tags$td(sprintf("%s [%s ; %s]", fr(fm[["rmsea"]], 3), fr(fm[["rmsea.ci.lower"]], 3), fr(fm[["rmsea.ci.upper"]], 3)),
                                                   span(class = "text-muted small", " (≤ 0,06)"))),
        tags$tr(tags$td("SRMR"), tags$td(fr(fm[["srmr"]], 3), span(class = "text-muted small", " (≤ 0,08)"))),
        tags$tr(tags$td("Paramètres estimés"), tags$td(as.integer(fm[["npar"]])))),
      if (isTRUE(r$non_ident) || length(r$arcs_bow)) div(class = "verdict-mauvais mb-2", strong("Modèle non identifié. "),
        if (length(r$arcs_bow)) sprintf("%s sont reliées à la fois par une flèche et par une corrélation d'erreurs : le modèle doit estimer deux paramètres à partir d'une seule corrélation. ",
                                        paste(sapply(strsplit(r$arcs_bow, "~"), function(z) paste(lib(z), collapse = " et ")), collapse = " ; ")),
        "lavaan ne peut pas calculer d'erreurs-types fiables : les estimations ne sont pas uniques et ne doivent pas être interprétées. Retirez la flèche ou la corrélation d'erreurs (ou ajoutez une variable instrumentale)."),
      div(class = paste0("verdict-", lec$niveau), lec$texte),
      p(class = "small text-muted mt-2", sprintf(
        "ddl = corrélations disponibles moins paramètres estimés. Chaque flèche retirée par rapport au modèle saturé ajoute une « contrainte » que les données peuvent contredire. N = %d.", r$n)),
      if (length(r$isoles)) div(class = "alert alert-warning mt-2", sprintf(
        "Sans flèche : %s. Le modèle suppose donc que cette variable n'est corrélée à aucune autre.",
        paste(lib(r$isoles), collapse = ", ")))
    )
  })

  output$coefs <- renderTable({
    cf <- coefs(); r2 <- res()$r2
    fr <- function(x, d = 2) ifelse(is.na(x), "—", get("fr", envir = globalenv())(x, d))
    fp <- function(x) ifelse(is.na(x), "—", get("fp", envir = globalenv())(x))
    out <- data.frame(Chemin = paste(lib(cf$de), "→", lib(cf$vers)), b = fr(cf$b), `E.-T.` = fr(cf$se),
               z = fr(cf$z), p = fp(cf$p), `β` = fr(cf$beta), check.names = FALSE)
    pe <- res()$pe; pe <- pe[pe$op == "~~" & pe$lhs != pe$rhs & pe$lhs %in% unique(cf$vers) & pe$rhs %in% unique(cf$vers), ]
    if (nrow(pe)) out <- rbind(out, data.frame(Chemin = paste("Erreurs", lib(pe$lhs), "↔", lib(pe$rhs)),
      b = fr(pe$est), `E.-T.` = fr(pe$se), z = fr(pe$z), p = fp(pe$pvalue), `β` = paste("r =", fr(pe$std.all)), check.names = FALSE))
    out
  }, align = "lrrrrr", sanitize.text.function = identity)
  output$lect_coefs <- renderUI({
    cf <- coefs(); r2 <- res()$r2
    i <- which.max(abs(cf$beta)); ns <- cf[!is.na(cf$p) & cf$p >= .05, ]
    tagList(
      p(sprintf("Le chemin le plus fort est %s → %s (β = %s) : une hausse d'un écart-type %s s'accompagne, les autres causes %s étant tenues constantes, d'une variation de %s écart-type %s.",
                lib(cf$de[i]), lib(cf$vers[i]), fr(cf$beta[i]), de_(lib(cf$de[i])), de_(lib(cf$vers[i])), fr(cf$beta[i]), de_(lib(cf$vers[i])))),
      if (nrow(ns)) p(sprintf("Non significatif au seuil de 0,05 : %s. Une flèche non significative n'est pas une preuve d'absence d'effet ; avec un petit N, la puissance manque.",
                              paste(paste(lib(ns$de), "→", lib(ns$vers)), collapse = " ; "))),
      p(sprintf("Part de variance expliquée : %s. Le reste (1 − R²) est la variance du terme d'erreur, inscrite dans son cercle : tout ce qui agit sur la variable sans figurer dans le modèle.",
                paste(sprintf("%s %s", lib(names(r2)), fr(r2)), collapse = " ; "))),
      if (nrow(covs_eff())) p("Une corrélation entre deux erreurs (arc violet) représente une cause commune non mesurée des deux variables, au-delà de ce que leurs causes modélisées expliquent."),
      p(class = "small text-muted", "b est exprimé en écarts-types des variables (elles sont centrées réduites avant l'estimation) ; β est la solution entièrement standardisée.")
    )
  })

  # Carte des résidus en tableau HTML : chaque case est cliquable et envoie
  # directement la paire de variables (aucun calcul de coordonnées).
  # Deux triangles : sous la diagonale, résidus de corrélation (observée −
  # reproduite); au-dessus, résidus standardisés (z). Toute case est cliquable.
  output$residus <- renderUI({
    r <- res2(); req(r$ok)
    rc <- r$rc; rz <- r$rz; v <- r$vars; k <- length(v)
    rampe <- colorRamp(c(COUL[["bleu"]], "#ffffff", COUL[["orange"]]))
    couleur <- function(x, lim) { z <- rampe((max(-lim, min(lim, x)) + lim) / (2 * lim)); rgb(z[1], z[2], z[3], maxColorValue = 255) }
    limc <- max(.15, max(abs(rc[lower.tri(rc)])))
    cellule <- function(i, j) {
      a <- v[min(i, j)]; b <- v[max(i, j)]
      if (i == j) return(tags$td(class = "resdiag", ""))
      if (i > j) { x <- rc[v[i], v[j]]; txt <- fr(x); st <- sprintf("background:%s;%s", couleur(x, limc), if (abs(x) > .10) "font-weight:700;" else "")
      } else {
        x <- if (is.null(rz)) NA else rz[v[i], v[j]]
        if (is.na(x)) return(tags$td(class = "rescell resz", `data-a` = a, `data-b` = b, "—"))
        txt <- fr(x, 1); st <- sprintf("background:%s;%s", couleur(x, 4), if (abs(x) > 1.96) "font-weight:700;" else "")
      }
      tags$td(class = paste("rescell", if (i < j) "resz"), `data-a` = a, `data-b` = b, style = st,
              title = sprintf("Décomposer %s – %s", lib(a), lib(b)), txt)
    }
    tagList(
      tags$table(class = "restab", tags$tbody(
        lapply(1:k, function(i) tags$tr(tags$th(class = "rlab", lib(v[i])), lapply(1:k, function(j) cellule(i, j)))),
        tags$tr(tags$th(), lapply(1:k, function(j) tags$th(class = "clab", lib(v[j])))))),
      p(class = "small mt-1", strong("Sous la diagonale : "), "résidus de corrélation (observée − reproduite) ; à signaler au-delà de ±0,10. ",
        strong("Au-dessus : "), "résidus standardisés (z) ; à signaler au-delà de ±1,96. ",
        "Un résidu nul (0,00 ou z = 0,0) concerne une paire que le modèle reproduit par construction."))
  })
  observeEvent(input$res_paire, {
    r <- res_ou_null(); req(r)
    a <- input$res_paire$a; b <- input$res_paire$b
    req(a %in% r$vars, b %in% r$vars, a != b)
    updateSelectInput(session, "dec_x", selected = a); updateSelectInput(session, "dec_y", selected = b)
    nav_select("res_onglets", "decomposer")
  })
  output$lect_residus <- renderUI({
    r <- res2(); req(r$ok)
    rc <- r$rc; v <- rownames(rc); ix <- which(lower.tri(rc), arr.ind = TRUE)
    val <- rc[ix]; k <- which.max(abs(val))
    if (abs(val[k]) <= .05) return(p("Aucun résidu ne dépasse 0,05 en valeur absolue : le modèle reproduit bien toutes les corrélations."))
    a <- v[ix[k, 1]]; b <- v[ix[k, 2]]
    nz <- if (is.null(r$rz)) NA else sum(abs(r$rz[upper.tri(r$rz)]) > 1.96, na.rm = TRUE)
    zab <- if (is.null(r$rz)) NA else r$rz[a, b]
    tagList(p(HTML(sprintf("Le plus grand écart concerne <b>%s</b> et <b>%s</b> : la corrélation observée est %s que la corrélation reproduite par le modèle (écart de %s%s). %s",
      lib(a), lib(b), if (val[k] > 0) "plus forte" else "plus faible", fr(abs(val[k])),
      if (!is.na(zab)) sprintf(", z = %s", fr(zab, 1)) else "",
      if (val[k] > 0) "Le modèle sous-estime leur lien : il manque peut-être un chemin (direct ou indirect) qui les relie." else "Le modèle surestime leur lien."))),
      if (!is.na(nz)) p(sprintf("%s. Le résidu brut dit l'ampleur de l'écart ; le résidu standardisé dit s'il dépasse ce que le hasard expliquerait. Avec un grand N, de petits écarts deviennent « significatifs ».",
        if (nz == 0) "Aucun résidu standardisé ne dépasse 1,96" else sprintf("%d résidu%s standardisé%s dépasse%s 1,96 en valeur absolue", nz, if (nz > 1) "s" else "", if (nz > 1) "s" else "", if (nz > 1) "nt" else ""))))
  })

  output$mi <- renderTable({
    r <- res2(); req(r$ok); mi <- r$mi
    validate(need(!is.null(mi) && nrow(mi) > 0, "Aucune flèche ajoutable (modèle saturé ou aucune piste récursive)."))
    mi <- head(mi[mi$mi >= 1, ], 6)
    validate(need(nrow(mi) > 0, "Aucune flèche ajoutée n'améliorerait sensiblement l'ajustement (tous les indices < 1)."))
    data.frame(`Modification possible` = ifelse(mi$op == "~", paste(lib(mi$rhs), "→", lib(mi$lhs)),
                                                paste("Erreurs", lib(mi$lhs), "↔", lib(mi$rhs))),
               `Baisse du χ²` = fr(mi$mi, 1), `Valeur attendue` = fr(mi$sepc.all), check.names = FALSE)
  }, align = "lrr")
  output$lect_mi <- renderUI(p(class = "small",
    "Chaque ligne estime de combien le χ² baisserait si l'on ajoutait cette flèche (1 ddl ; une baisse > 3,84 est significative à 0,05). ",
    strong("Ce n'est qu'une piste : "), "ajoutez une flèche seulement si elle a un sens théorique et un ordre causal plausible. Ajouter toutes les flèches suggérées mène à un modèle taillé sur mesure pour cet échantillon.",
    if (isTRUE(input$avance)) tagList(" En mode avancé, la liste propose aussi des corrélations d'erreurs (« Erreurs A ↔ B ») : c'est la modification la plus facile à justifier après coup, donc la plus tentante. Demandez-vous quelle cause commune non mesurée la justifierait.")))

  output$ui_dec_x <- renderUI({ a <- actives(); selectInput("dec_x", "Variable 1", setNames(a, lib(a)), isolate(if (isTRUE(input$dec_x %in% a)) input$dec_x else a[1])) })
  output$ui_dec_y <- renderUI({ a <- actives(); selectInput("dec_y", "Variable 2", setNames(a, lib(a)), isolate(if (isTRUE(input$dec_y %in% a)) input$dec_y else a[length(a)])) })
  output$dec_diag <- renderUI({
    r <- res2(); req(r$ok, input$dec_x, input$dec_y, input$dec_x != input$dec_y, input$dec_x %in% r$vars, input$dec_y %in% r$vars)
    hl <- chemins_paire(r$edges, input$dec_x, input$dec_y, covs = r$covs)
    svg_diagramme(sc()$vars, r$edges, coefs_aff(coefs()), interactif = FALSE, masques = masques(),
                  hl = hl, rexo = cor(donnees_eff()), hauteur = 470,
                  erreurs = if (nrow(r$covs)) erreurs_aff(r, TRUE) else NULL, covs = covs_aff(r))
  })
  output$decompo <- renderUI({
    r <- res2(); req(r$ok, input$dec_x, input$dec_y, input$dec_x %in% r$vars, input$dec_y %in% r$vars)
    validate(need(input$dec_x != input$dec_y, "Choisissez deux variables différentes."))
    k <- decomposer_correlation(r, input$dec_x, input$dec_y)
    layout_columns(col_widths = c(6, 6),
      tags$table(class = "table table-sm",
        tags$tr(tags$td(strong("Corrélation observée")), tags$td(strong(fr(k$r_obs, 3)))),
        tags$tr(tags$td(sprintf("Effet direct %s → %s", lib(k$cause), lib(k$effet))), tags$td(fr(k$direct, 3))),
        tags$tr(tags$td("+ Effets indirects (par des intermédiaires)"), tags$td(fr(k$indirect, 3))),
        tags$tr(tags$td("+ Partie non causale (causes communes, corrélations entre exogènes ou entre erreurs)"), tags$td(fr(k$non_causal, 3))),
        tags$tr(tags$td(em("= Corrélation reproduite par le modèle")), tags$td(em(fr(k$r_rep, 3)))),
        tags$tr(tags$td("Résidu (observée − reproduite)"), tags$td(fr(k$residu, 3)))),
      div(p(sprintf("Sur une corrélation de %s, le modèle attribue %s à l'influence causale de « %s » sur « %s » (%s directe, %s indirecte) et %s à des sources non causales. %s",
        fr(k$r_obs), fr(k$direct + k$indirect), lib(k$cause), lib(k$effet), fr(k$direct), fr(k$indirect), fr(k$non_causal),
        if (abs(k$residu) > .10) "Le résidu est important : le modèle explique mal cette corrélation." else "")),
      p(class = "small text-muted", "C'est la règle de traçage de Wright : une corrélation se décompose en la somme des chemins qui relient les deux variables dans le diagramme. « Causal » signifie ici « causal selon le modèle », pas démontré par les données.")))
  })

  output$cor_obs <- renderTable({
    R <- cor(donnees_eff()); colnames(R) <- rownames(R) <- lib(colnames(R))
    R[upper.tri(R)] <- NA
    out <- as.data.frame(apply(R, 2, function(x) ifelse(is.na(x), "", fr(x))))
    cbind(Variable = rownames(R), out)
  }, align = "l")
  output$desc <- renderTable({
    d <- donnees_eff()
    data.frame(Variable = lib(names(d)), Moyenne = fr(colMeans(d)), `Écart-type` = fr(sapply(d, sd)),
               check.names = FALSE)
  }, align = "lrr")

  # ── Effets indirects ──
  eff <- eventReactive(input$go_eff, {
    req(nrow(edges_eff()) > 0)
    cv <- covs_eff()
    # Avec erreurs corrélées, chaque échantillon est réestimé par ML (plus lent) : 500 au plus.
    B <- if (nrow(cv)) min(input$nboot, 500) else input$nboot
    if (nrow(cv) && length(paires_arc(edges_eff(), cv))) validate("Modèle non identifié (flèche et corrélation d'erreurs entre les mêmes variables) : les effets ne peuvent pas être estimés.")
    e <- withProgress(message = sprintf("Bootstrap en cours (%d échantillons)…", B),
      decomposer_effets(donnees_eff(), edges_eff(), B_boot = B, graine = input$graine, covs = cv))
    if (!is.null(e)) { e <- e[order(-abs(e$total)), ]; attr(e, "edges") <- edges_eff(); attr(e, "covs") <- cv; attr(e, "B") <- B }
    e
  })
  output$tab_eff <- renderDT({
    e <- eff(); validate(need(!is.null(e), "Aucun effet à calculer."))
    datatable(data.frame(Cause = lib(e$cause), Effet = lib(e$effet), Direct = fr(e$direct, 3),
                         Indirect = fr(e$indirect, 3), `IC 95 % indirect` = ifelse(e$indirect == 0, "—", sprintf("[%s ; %s]", fr(e$ind_lo, 3), fr(e$ind_hi, 3))),
                         Total = fr(e$total, 3), `IC 95 % total` = sprintf("[%s ; %s]", fr(e$tot_lo, 3), fr(e$tot_hi, 3)), check.names = FALSE),
              rownames = FALSE, selection = list(mode = "single", selected = 1),
              options = list(dom = "t", pageLength = 50, ordering = FALSE))
  })
  ligne_eff <- reactive({ e <- eff(); req(e); i <- input$tab_eff_rows_selected; if (!length(i)) i <- 1; e[i, ] })
  output$titre_eff_diag <- renderText({ x <- ligne_eff(); sprintf("Les chemins de %s vers %s", lib(x$cause), lib(x$effet)) })
  output$eff_diag <- renderUI({
    x <- ligne_eff(); e <- attr(eff(), "edges"); cv <- attr(eff(), "covs"); r <- res_ou_null()
    meme <- !is.null(r) && meme_modele(r$edges, e, r$covs, cv)
    co <- if (meme) coefs_aff(coefs()) else NULL
    tagList(svg_diagramme(sc()$vars, e, co, interactif = FALSE, masques = masques(),
                          hl = chemins_paire(e, x$cause, x$effet, non_causal = FALSE), hauteur = 470,
                          covs = if (nrow(cv)) cv else NULL),
      p(class = "mt-2", sprintf("Effet total %s = direct %s + indirect %s. Chaque chemin indirect vaut le produit des β le long de ses flèches ; l'effet indirect est la somme de ces produits.",
                                fr(x$total, 3), fr(x$direct, 3), fr(x$indirect, 3))))
  })
  output$lect_eff <- renderUI({
    e <- eff(); req(e)
    ind <- e[e$indirect != 0, ]
    if (!nrow(ind)) return(p("Le modèle ne contient aucun chemin indirect : tous les effets sont directs."))
    lignes <- lapply(seq_len(nrow(ind)), function(i) {
      x <- ind[i, ]; sig <- x$ind_lo > 0 | x$ind_hi < 0
      type <- if (x$direct == 0 && sig) "médiation complète selon ce modèle (aucune flèche directe)"
              else if (sig) "médiation partielle (il existe aussi une flèche directe)" else "effet indirect non distinct de zéro"
      tags$li(sprintf("%s → %s : indirect %s, IC 95 %% [%s ; %s] — %s.", lib(x$cause), lib(x$effet),
                      fr(x$indirect, 3), fr(x$ind_lo, 3), fr(x$ind_hi, 3), type))
    })
    tagList(tags$ul(lignes),
      p(class = "small text-muted", "« Médiation complète » décrit le modèle choisi : si vous n'avez pas mis de flèche directe, l'effet direct vaut zéro par construction. Vérifiez avec les indices de modification et les résidus que cette absence est soutenue par les données."))
  })

  # ── Comparer ──
  observeEvent(input$memo, {
    r <- tryCatch(res(), error = function(e) NULL)
    if (is.null(r) || !r$ok) { showNotification("Le modèle actuel n'est pas estimable.", type = "error"); return() }
    m <- memo(); nom <- trimws(input$nom_mod); if (!nzchar(nom)) nom <- paste("Modèle", length(m) + 1)
    if (length(m) >= 5) m <- m[-1]
    m[[nom]] <- list(edges = edges_eff(), covs = r$covs, fm = r$fm, graine = input$graine, n = input$n,
                     donnees = cle_donnees(), masques = masques())
    memo(m)
    updateTextInput(session, "nom_mod", value = paste("Modèle", LETTERS[min(26, length(m) + 1)]))
  })
  observeEvent(input$vider_memo, memo(list()))
  output$tab_memo <- renderTable({
    m <- memo(); validate(need(length(m) > 0, "Mémorisez le modèle affiché dans Construire et évaluer pour commencer."))
    do.call(rbind, lapply(names(m), function(k) { f <- m[[k]]$fm
      data.frame(`Modèle` = k, `Flèches` = nrow(m[[k]]$edges), `Erreurs corrélées` = if (is.null(m[[k]]$covs)) 0L else nrow(m[[k]]$covs), `χ²` = fr(f[["chisq"]]), ddl = as.integer(f[["df"]]),
                 CFI = fr(f[["cfi"]], 3), RMSEA = fr(f[["rmsea"]], 3), SRMR = fr(f[["srmr"]], 3),
                 AIC = fr(f[["aic"]], 1), BIC = fr(f[["bic"]], 1), check.names = FALSE) }))
  }, align = "lrrrrrrrrr")
  output$lect_memo <- renderUI({
    m <- memo(); req(length(m) >= 2)
    if (length(unique(sapply(m, `[[`, "donnees"))) > 1)
      return(div(class = "alert alert-warning", "Attention : ces modèles n'ont pas tous été estimés sur les mêmes données (graine, N ou variables mesurées différents). AIC, BIC et χ² ne sont alors pas comparables."))
    aic <- sapply(m, function(x) x$fm[["aic"]]); bic <- sapply(m, function(x) x$fm[["bic"]])
    p(sprintf("Plus petit AIC : %s ; plus petit BIC : %s. Ces critères pèsent l'ajustement contre la complexité ; ils classent des modèles, ils ne disent pas si le meilleur est bon.",
              names(m)[which.min(aic)], names(m)[which.min(bic)]))
  })
  output$ui_cmp <- renderUI({
    m <- memo(); if (length(m) < 2) return(p(class = "text-muted", "Mémorisez au moins deux modèles."))
    tagList(selectInput("cmp1", "Modèle 1", names(m), names(m)[1]), selectInput("cmp2", "Modèle 2", names(m), names(m)[2]))
  })
  output$cmp_res <- renderUI({
    m <- memo(); req(length(m) >= 2, input$cmp1 %in% names(m), input$cmp2 %in% names(m), input$cmp1 != input$cmp2)
    a <- m[[input$cmp1]]; b <- m[[input$cmp2]]
    if (a$donnees != b$donnees) return(div(class = "alert alert-warning", "Ces deux modèles n'ont pas été estimés sur les mêmes données (graine, N ou variables mesurées différents)."))
    emb <- emboites(a$edges, b$edges, a$covs, b$covs)
    if (a$fm[["df"]] == b$fm[["df"]] && abs(a$fm[["chisq"]] - b$fm[["chisq"]]) < 1e-6)
      return(div(class = "alert alert-info", HTML(sprintf("<b>Modèles équivalents</b> : même χ² (%s) et mêmes ddl (%d). Les données ne permettent pas de choisir entre ces deux représentations ; seule la théorie (ou le plan de recherche) le peut.",
                                                          fr(a$fm[["chisq"]]), as.integer(a$fm[["df"]])))))
    if (emb == 0) return(p(HTML(sprintf("Ces modèles ne sont <b>pas emboîtés</b> : le test du χ² de différence ne s'applique pas. Comparez AIC (%s contre %s) et BIC (%s contre %s) : le plus petit est préféré.",
                                       fr(a$fm[["aic"]], 1), fr(b$fm[["aic"]], 1), fr(a$fm[["bic"]], 1), fr(b$fm[["bic"]], 1)))))
    simple <- if (emb == 1) a else b; complexe <- if (emb == 1) b else a
    nsimple <- if (emb == 1) input$cmp1 else input$cmp2; ncomplexe <- if (emb == 1) input$cmp2 else input$cmp1
    dchi <- simple$fm[["chisq"]] - complexe$fm[["chisq"]]; ddf <- simple$fm[["df"]] - complexe$fm[["df"]]
    pv <- pchisq(dchi, ddf, lower.tail = FALSE)
    p(HTML(sprintf("<b>%s</b> est emboîté dans <b>%s</b> (il en retire %d flèche(s)). Δχ² = %s, Δddl = %d, p %s. %s",
      nsimple, ncomplexe, as.integer(ddf), fr(dchi), as.integer(ddf), fpe(pv),
      if (pv < .05) sprintf("Retirer ces flèches dégrade significativement l'ajustement : les données soutiennent le modèle plus complet (%s).", ncomplexe)
      else sprintf("Retirer ces flèches ne dégrade pas significativement l'ajustement : on peut préférer le modèle plus simple (%s), par parcimonie.", nsimple))))
  })
  output$cmp_d1 <- renderUI({ m <- memo(); req(input$cmp1 %in% names(m)); tagList(strong(input$cmp1), svg_diagramme(sc()$vars, m[[input$cmp1]]$edges, interactif = FALSE, masques = m[[input$cmp1]]$masques, covs = m[[input$cmp1]]$covs)) })
  output$cmp_d2 <- renderUI({ m <- memo(); req(input$cmp2 %in% names(m)); tagList(strong(input$cmp2), svg_diagramme(sc()$vars, m[[input$cmp2]]$edges, interactif = FALSE, masques = m[[input$cmp2]]$masques, covs = m[[input$cmp2]]$covs)) })

  # ── Répliquer l'étude ──
  observeEvent(input$n, updateSliderInput(session, "rep_n", value = input$n))
  repl <- eventReactive(input$go_rep, {
    e <- edges_eff()
    validate(need(nrow(e) > 0, "Le modèle actuel ne contient aucune flèche."))
    cv <- covs_eff()
    validate(need(!length(paires_arc(e, cv)), "Modèle non identifié (flèche et corrélation d'erreurs entre les mêmes variables) : impossible à répliquer."))
    out <- withProgress(message = "Réplications en cours…",
      repliquer(input$scen, e, actives(), input$rep_n, as.integer(input$rep_R), graine = input$graine, covs_u = cv))
    out$masques <- masques(); out$vrai_exact <- !length(masques()) && meme_modele(e, sc()$vrai, cv, vrai_cov(sc()))
    out
  })
  output$rep_tab <- renderUI(VMh({
    x <- repl()
    pct <- function(z) paste0(fr(100 * mean(z, na.rm = TRUE), 0), " %")
    ligne <- function(nom, d, df) tags$tr(tags$td(strong(nom)), tags$td(df),
      tags$td(if (df > 0) pct(d$pvalue < .05) else "—"), tags$td(if (df > 0) pct(d$cfi >= .95) else "—"),
      tags$td(if (df > 0) pct(d$rmsea <= .06) else "—"))
    rej_u <- if (x$df_u > 0) mean(x$u$pvalue < .05) else NA; rej_v <- mean(x$v$pvalue < .05)
    txt <- if (is.na(rej_u) && x$vrai_exact) "Votre modèle est le vrai modèle, et il est saturé (0 ddl) : il s'ajuste parfaitement à chaque réplication. Seuls les coefficients ci-dessous disent quelque chose : leur dispersion montre ce que le hasard d'échantillonnage peut faire."
      else if (x$vrai_exact) sprintf("Votre modèle est le vrai modèle : il n'est rejeté que %s des fois, ce qui est le taux d'erreur attendu (5 %%). Un modèle juste est parfois rejeté par malchance.", pct(x$u$pvalue < .05))
      else if (is.na(rej_u)) "Votre modèle est saturé (0 ddl) : il s'ajuste parfaitement à chaque réplication, qu'il soit juste ou non. Son ajustement ne peut rien révéler ; seuls les coefficients ci-dessous disent quelque chose."
      else if (rej_u < .5) sprintf("Votre modèle diffère du vrai modèle, mais avec N = %d le test du χ² ne le rejette que dans %s des réplications : la puissance manque pour détecter l'erreur. Augmentez N et relancez.", x$n, pct(x$u$pvalue < .05))
      else if (rej_u < .9) sprintf("Votre modèle diffère du vrai modèle ; avec N = %d, le test du χ² le rejette dans %s des réplications. Une seule étude a donc une chance réelle de passer à côté de l'erreur.", x$n, pct(x$u$pvalue < .05))
      else sprintf("Avec N = %d, le test du χ² détecte presque toujours l'erreur de spécification de votre modèle (%s des réplications).", x$n, pct(x$u$pvalue < .05))
    tagList(
      tags$table(class = "table table-sm",
        tags$thead(tags$tr(tags$th(""), tags$th("ddl"), tags$th("χ² rejette (p < 0,05)"), tags$th("CFI ≥ 0,95"), tags$th("RMSEA ≤ 0,06"))),
        tags$tbody(ligne("Votre modèle", x$u, x$df_u), ligne("Vrai modèle", x$v, x$df_v))),
      p(if (x$df_v > 0) sprintf("%d réplications de N = %d. Le vrai modèle est rejeté dans %s des cas : c'est le risque α de 5 %%, puisqu'il est juste.", x$R, x$n, pct(x$v$pvalue < .05))
        else sprintf("%d réplications de N = %d. Le vrai modèle est saturé : son ajustement ne peut pas être testé.", x$R, x$n)),
      div(class = if (x$vrai_exact) "verdict-bon" else "verdict-acceptable", txt),
      if (length(x$masques)) div(class = "verdict-acceptable mt-2", sprintf(
        "Variables non mesurées : %s. Le vrai modèle est ajusté avec toutes les variables ; le vôtre, sans elles. Un modèle peut s'ajuster très bien et donner des coefficients faux : regardez leur distribution ci-dessous.",
        paste(lib(x$masques), collapse = ", "))))
  }))
  output$rep_plot <- renderPlot({
    x <- repl(); e <- x$edges; req(all(c(e$de, e$vers) %in% sc()$vars$nom))
    d <- data.frame(chemin = factor(rep(paste(lib(e$de), "→", lib(e$vers)), each = x$R), levels = paste(lib(e$de), "→", lib(e$vers))),
                    beta = as.vector(x$beta))
    ref <- data.frame(chemin = factor(levels(d$chemin), levels = levels(d$chemin)), vrai = x$vrai_beta,
                      moy = colMeans(x$beta))
    ggplot(d, aes(beta)) + geom_histogram(bins = 30, fill = COUL[["bleu"]], colour = "white", alpha = .85) +
      geom_vline(data = ref, aes(xintercept = vrai), colour = COUL[["rouge"]], linewidth = 1.3) +
      geom_vline(data = ref, aes(xintercept = moy), colour = "#173d61", linetype = "dashed", linewidth = 1) +
      facet_wrap(~chemin, scales = "free", ncol = 2) +
      labs(x = "β estimé", y = "Nombre de réplications") + theme_minimal(base_size = 16) +
      theme(strip.text = element_text(face = "bold", size = 15))
  }, height = function() { x <- tryCatch(repl(), error = function(e) NULL); if (is.null(x)) 300 else 230 * ceiling(nrow(x$edges) / 2) + 60 })
  output$rep_lect <- renderUI(VMh({
    x <- repl(); req(all(c(x$edges$de, x$edges$vers) %in% sc()$vars$nom)); e <- x$edges; m <- colMeans(x$beta)
    q <- apply(x$beta, 2, quantile, c(.025, .975))
    lignes <- lapply(seq_len(nrow(e)), function(i) {
      biais <- m[i] - x$vrai_beta[i]
      tags$li(sprintf("%s : vrai β = %s, moyenne des estimations = %s, 95 %% des estimations entre %s et %s%s",
        paste(lib(e$de[i]), "→", lib(e$vers[i])), fr(x$vrai_beta[i]), fr(m[i]), fr(q[1, i]), fr(q[2, i]),
        if (abs(biais) > .05) sprintf(" — biais de %s%s : le modèle ne correspond pas au vrai modèle, et cette flèche absorbe des chemins qui manquent.",
                                       if (biais > 0) "+" else "", fr(biais)) else " — pas de biais notable."))
    })
    tagList(p(class = "small", span(style = paste0("color:", COUL[["rouge"]], ";font-weight:600"), "Trait rouge : vrai β"),
              " (0 si la flèche n'existe pas dans le vrai modèle). ", strong("Tirets : "), "moyenne des estimations."),
      tags$ul(lignes),
      p(class = "small text-muted", "La largeur de chaque histogramme montre la variabilité d'échantillonnage : elle rétrécit quand N augmente. Un biais, lui, ne diminue pas avec N : seul un meilleur modèle le corrige."))
  }))

  # ── Vérité ──
  comparaison_vrai <- reactive({
    e <- edges_eff(); v <- sc()$vrai; mq <- masques()
    ke <- paste(e$de, e$vers); kv <- paste(v$de, v$vers)
    tous <- rbind(e, v[!kv %in% ke, c("de", "vers")])
    kt <- paste(tous$de, tous$vers)
    statut <- ifelse(kt %in% ke & kt %in% kv, "juste", ifelse(kt %in% ke, "superflue", "manquante"))
    nm <- tous$de %in% mq | tous$vers %in% mq
    # corrélations d'erreurs : celles du modèle et celles du vrai modèle
    cu <- covs_eff(); cvr <- vrai_cov(sc()); vr <- sc()$cov_err
    ku <- cle_cov(cu); kv2 <- cle_cov(cvr)
    ctous <- rbind(cu, cvr[!kv2 %in% ku, , drop = FALSE])
    kc <- cle_cov(ctous)
    cstat <- ifelse(kc %in% ku & kc %in% kv2, "juste", ifelse(kc %in% ku, "superflue", "manquante"))
    list(tous = tous, statut = statut, beta = v$beta[match(kt, kv)], non_mes = nm,
         ctous = ctous, cstat = cstat, cvrai = if (is.null(vr)) rep(NA, nrow(ctous)) else vr$r[match(kc, cle_cov(vr))],
         cnm = ctous$a %in% mq | ctous$b %in% mq)
  })
  output$diag_vrai <- renderUI({ cv <- comparaison_vrai()
    svg_diagramme(sc()$vars, cv$tous, interactif = FALSE, vrai = cv$statut, masques = masques(),
                  covs = if (nrow(cv$ctous)) cv$ctous else NULL, cov_vrai = cv$cstat) })
  output$tab_vrai <- renderTable({
    cv <- comparaison_vrai(); cf <- tryCatch(coefs(), error = function(e) NULL)
    est <- if (is.null(cf)) NA else cf$beta[match(paste(cv$tous$de, cv$tous$vers), paste(cf$de, cf$vers))]
    data.frame(Chemin = paste(lib(cv$tous$de), "→", lib(cv$tous$vers)),
               Statut = ifelse(cv$non_mes, "manquante (variable non mesurée)",
                               c(juste = "présente dans les deux", superflue = "superflue", manquante = "manquante")[cv$statut]),
               `β vrai` = ifelse(is.na(cv$beta), "0", fr(cv$beta)), `β estimé` = ifelse(is.na(est), "—", fr(est)), check.names = FALSE) -> out
    if (nrow(cv$ctous)) {
      r <- res_ou_null(); ec <- if (is.null(r)) NULL else r$err_cov
      est2 <- if (is.null(ec) || !nrow(ec)) rep(NA, nrow(cv$ctous)) else ec$r[match(cle_cov(cv$ctous), cle_cov(ec))]
      out <- rbind(out, data.frame(Chemin = paste("Erreurs", lib(cv$ctous$a), "↔", lib(cv$ctous$b)),
        Statut = ifelse(cv$cnm, "manquante (variable non mesurée)",
                        c(juste = "présente dans les deux", superflue = "superflue", manquante = "manquante")[cv$cstat]),
        `β vrai` = ifelse(is.na(cv$cvrai), "r = 0", paste("r =", fr(cv$cvrai))),
        `β estimé` = ifelse(is.na(est2), "—", paste("r =", fr(est2))), check.names = FALSE))
    }
    names(out) <- VM(names(out)); out
  }, align = "llrr")
  output$lect_vrai <- renderUI(VMh({
    cv <- comparaison_vrai(); n <- table(factor(cv$statut, c("juste", "superflue", "manquante")))
    tagList(p(sprintf("Votre modèle retrouve %d des %d flèches du vrai modèle, en ajoute %d absente(s) du vrai modèle et en omet %d. Une flèche superflue coûte peu en ajustement (son β estimé devrait être proche de 0) ; une flèche manquante se voit dans les résidus et les indices de modification — si l'échantillon est assez grand pour la détecter.",
              n[["juste"]], nrow(sc()$vrai), n[["superflue"]], n[["manquante"]])),
      if (length(masques())) div(class = "verdict-acceptable", sprintf(
        "Variables non mesurées : %s. Les β estimés des autres flèches peuvent être biaisés : ils absorbent les chemins qui passaient par ces variables. Comparez la colonne « β vrai » à « β estimé ».",
        paste(lib(masques()), collapse = ", "))))
  }))

  # ── Rapport ──
  # ── Rapport : un document complet, à compléter par la justification théorique ──
  tab_html <- function(df, align = NULL) {
    al <- if (is.null(align)) rep("left", ncol(df)) else align
    tags$table(class = "table table-sm rapport-tab",
      tags$thead(tags$tr(lapply(seq_along(df), function(j) tags$th(style = sprintf("text-align:%s", al[j]), names(df)[j])))),
      tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(seq_along(df), function(j)
        tags$td(style = sprintf("text-align:%s", al[j]), HTML(as.character(df[i, j]))))))))
  }
  rapport_html <- reactive({
    r <- res(); req(r$ok); cf <- coefs(); fm <- r$fm; lec <- lecture_ajustement(fm)
    d <- donnees_eff(); v <- r$vars; en <- unique(r$edges$vers); ex <- setdiff(unique(r$edges$de), en)
    k <- length(ex); pp <- length(v); infos <- pp * (pp + 1) / 2 - k * (k + 1) / 2
    type <- if (length(r$arcs_bow)) "non récursif (flèche et corrélation d'erreurs entre les mêmes variables : non identifié)"
            else if (nrow(r$covs)) "partiellement récursif (erreurs corrélées entre variables non reliées par une flèche)" else "récursif (sans boucle, erreurs indépendantes)"
    nar <- function(x) ifelse(is.na(x), "—", x)
    # Coefficients
    tc <- data.frame(Chemin = paste(lib(cf$de), "→", lib(cf$vers)), b = nar(fr(cf$b)), `E.-T.` = nar(fr(cf$se)), z = nar(fr(cf$z)),
                     p = nar(fp(cf$p)), `β` = nar(fr(cf$beta)), check.names = FALSE)
    if (nrow(r$err_cov)) tc <- rbind(tc, data.frame(Chemin = paste("Erreurs", lib(r$err_cov$a), "↔", lib(r$err_cov$b)), b = "", `E.-T.` = "", z = "",
                                                    p = nar(fp(r$err_cov$p)), `β` = paste("r =", fr(r$err_cov$r)), check.names = FALSE))
    # Résidus et pistes
    ix <- which(lower.tri(r$rc), arr.ind = TRUE); vr <- r$rc[ix]; o <- head(order(-abs(vr)), 3)
    rn <- rownames(r$rc)
    tres <- data.frame(Paire = paste(lib(rn[ix[o, 2]]), "–", lib(rn[ix[o, 1]])), `Résidu` = fr(vr[o]),
                       z = if (is.null(r$rz)) "—" else nar(fr(r$rz[cbind(rn[ix[o, 1]], rn[ix[o, 2]])], 1)), check.names = FALSE)
    mi <- r$mi; mi <- if (is.null(mi)) NULL else head(mi[mi$mi >= 3.84, ], 3)
    # Effets (s'ils ont été calculés pour ce modèle)
    e <- tryCatch(eff(), error = function(err) NULL)
    e_ok <- !is.null(e) && meme_modele(attr(e, "edges"), r$edges, attr(e, "covs"), r$covs)
    # Historique et comparaisons
    j <- journal(); m <- memo(); ok_m <- reussies()[[input$scen]]
    tagList(
      h3(sprintf("Analyse des chemins — %s", sc()$titre)),
      p(class = "text-muted", sprintf("Rapport produit par simPath le %s.", format(Sys.Date(), "%d/%m/%Y"))),
      p(sc()$histoire),

      h4("1. Données"),
      p(sprintf("%s, %d variables observées.%s",
                if (pub()) sprintf("N = %d observations : données de l'étude publiée, reconstituées à partir de sa matrice (%s)", r$n, sc()$publie$source)
                else sprintf("N = %d observations simulées (graine %d)", r$n, input$graine), length(v),
                if (length(masques())) sprintf(" Variables non mesurées dans cette étude : %s.", paste(lib(masques()), collapse = ", ")) else "")),
      tab_html(data.frame(Variable = lib(names(d)), Moyenne = fr(colMeans(d)), `Écart-type` = fr(sapply(d, sd)), check.names = FALSE), c("left", "right", "right")),
      { R <- cor(d); R[upper.tri(R, diag = TRUE)] <- NA
        tab_html(cbind(Variable = lib(names(d)), as.data.frame(apply(R, 2, function(x) ifelse(is.na(x), "", fr(x))), check.names = FALSE)) |>
                   setNames(c("Corrélations", lib(names(d)))), c("left", rep("right", ncol(d)))) },

      h4("2. Modèle"),
      svg_diagramme(sc()$vars, edges_eff(), coefs_aff(cf), r$r2, interactif = FALSE, masques = masques(), rexo = cor(d),
                    erreurs = erreurs_aff(r, TRUE), covs = covs_aff(r)),
      tags$ul(
        tags$li(sprintf("Variables exogènes : %s. Variables endogènes : %s.", if (k) paste(lib(ex), collapse = ", ") else "aucune",
                        paste(lib(en), collapse = ", "))),
        tags$li(sprintf("Flèches (%d) : %s.", nrow(r$edges), paste(paste(lib(r$edges$de), "→", lib(r$edges$vers)), collapse = " ; "))),
        if (nrow(r$covs)) tags$li(sprintf("Erreurs corrélées : %s.", paste(paste(lib(r$covs$a), "↔", lib(r$covs$b)), collapse = " ; "))),
        if (length(r$isoles)) tags$li(sprintf("Sans flèche (supposées non corrélées aux autres) : %s.", paste(lib(r$isoles), collapse = ", "))),
        tags$li(sprintf("Type de modèle : %s.", type)),
        tags$li(sprintf("Degrés de liberté : %d informations − %d paramètres = %d.", as.integer(infos), as.integer(fm[["npar"]]), as.integer(fm[["df"]])))),
      p(class = "text-muted", em("À compléter : la justification théorique de chaque flèche, de leur sens et des flèches absentes.")),

      h4("3. Démarche"),
      if (!is.null(j) && nrow(j)) tagList(p("Modifications successives apportées au modèle pendant la séance (de la plus ancienne à la plus récente) :"),
        tab_html(data.frame(`Étape` = seq_len(nrow(j)), Modification = j$quoi,
                            `χ² (ddl)` = ifelse(is.na(j$chisq), "—", sprintf("%s (%d)", fr(j$chisq, 1), as.integer(j$df))),
                            CFI = ifelse(is.na(j$cfi), "—", fr(j$cfi, 3)), check.names = FALSE), c("right", "left", "right", "right"))),
      p(class = "text-muted", em("Toute modification guidée par les résidus ou les indices de modification doit être signalée comme telle et confirmée sur d'autres données.")),

      h4("4. Ajustement global"),
      tab_html(data.frame(Indice = c("χ² (ddl)", "p", "CFI", "RMSEA [IC 90 %]", "SRMR"),
        Valeur = c(sprintf("%s (%d)", fr(fm[["chisq"]]), as.integer(fm[["df"]])), if (fm[["df"]] > 0) fp(fm[["pvalue"]]) else "—",
                   fr(fm[["cfi"]], 3), sprintf("%s [%s ; %s]", fr(fm[["rmsea"]], 3), fr(fm[["rmsea.ci.lower"]], 3), fr(fm[["rmsea.ci.upper"]], 3)), fr(fm[["srmr"]], 3)),
        `Repère` = c("—", "> 0,05", "≥ 0,95", "≤ 0,06", "≤ 0,08"), check.names = FALSE), c("left", "right", "right")),
      p(lec$texte),
      if (isTRUE(r$non_ident) || length(r$arcs_bow)) p(strong("Attention : modèle non identifié ; les estimations ne doivent pas être interprétées.")),

      h4("5. Coefficients"),
      tab_html(tc, c("left", rep("right", 5))),
      tab_html(data.frame(Variable = lib(names(r$r2)), `R²` = fr(r$r2), `Variance d'erreur (1 − R²)` = fr(r$err_var[names(r$r2)]), check.names = FALSE),
               c("left", "right", "right")),
      { i <- which.max(abs(cf$beta))
        p(sprintf("Le chemin le plus fort est %s → %s (β = %s). Les coefficients sont des effets partiels : chacun tient constantes les autres causes de la même variable.",
                  lib(cf$de[i]), lib(cf$vers[i]), fr(cf$beta[i]))) },

      h4("6. Diagnostic"),
      p("Plus grands résidus de corrélation (observée − reproduite) :"), tab_html(tres, c("left", "right", "right")),
      if (!is.null(mi) && nrow(mi)) tagList(p("Modifications suggérées (indice > 3,84) :"),
        tab_html(data.frame(Modification = ifelse(mi$op == "~", paste(lib(mi$rhs), "→", lib(mi$lhs)), paste("Erreurs", lib(mi$lhs), "↔", lib(mi$rhs))),
                            `Baisse du χ²` = fr(mi$mi, 1), `Valeur attendue` = fr(mi$sepc.all), check.names = FALSE), c("left", "right", "right")))
      else p("Aucun indice de modification ne dépasse 3,84."),

      h4("7. Effets directs, indirects et totaux"),
      if (e_ok) tagList(
        tab_html(data.frame(Cause = lib(e$cause), Effet = lib(e$effet), Direct = fr(e$direct, 3), Indirect = fr(e$indirect, 3),
                            `IC 95 % indirect` = ifelse(e$indirect == 0, "—", sprintf("[%s ; %s]", fr(e$ind_lo, 3), fr(e$ind_hi, 3))),
                            Total = fr(e$total, 3), check.names = FALSE), c("left", "left", rep("right", 4))),
        p(class = "small text-muted", sprintf("Intervalles bootstrap percentile (%d rééchantillonnages).", attr(e, "B"))))
      else p(class = "text-muted", em("Calculez les effets dans l'onglet Effets indirects pour les inclure ici.")),

      if (length(m)) tagList(h4("8. Modèles comparés"),
        tab_html(do.call(rbind, lapply(names(m), function(x) { f <- m[[x]]$fm
          data.frame(`Modèle` = x, `χ² (ddl)` = sprintf("%s (%d)", fr(f[["chisq"]]), as.integer(f[["df"]])), CFI = fr(f[["cfi"]], 3),
                     RMSEA = fr(f[["rmsea"]], 3), AIC = fr(f[["aic"]], 1), BIC = fr(f[["bic"]], 1), check.names = FALSE) })),
          c("left", rep("right", 5)))),

      if (!is.null(ok_m) && any(ok_m)) tagList(h4("Missions réussies"),
        tags$ul(lapply(which(ok_m), function(i) tags$li(MISSIONS[[input$scen]][[i]]$texte)))),

      h4("Réserves"),
      tags$ul(tags$li("Le modèle exprime des hypothèses causales ; un bon ajustement ne les démontre pas, et des modèles équivalents s'ajustent exactement aussi bien."),
              if (k >= 2) tags$li("Exemple de modèle équivalent : remplacer la corrélation entre deux variables exogènes par une flèche, dans un sens ou dans l'autre."),
              if (length(masques())) tags$li("Des variables n'ont pas été mesurées : les coefficients des autres flèches peuvent absorber les chemins qui passaient par elles."),
              tags$li("Les variables sont supposées mesurées sans erreur ; l'erreur de mesure atténue les coefficients."),
              tags$li("Données transversales : l'ordre causal repose sur la théorie, non sur les données.")))
  })
  output$rapport <- renderUI(rapport_html())
  output$dl_rapport <- downloadHandler(
    filename = function() paste0("simPath_", input$scen, ".html"),
    content = function(file) writeLines(c("<!DOCTYPE html><html lang='fr'><head><meta charset='utf-8'><title>Rapport simPath</title>",
      "<style>body{font-family:Georgia,serif;max-width:900px;margin:2rem auto;line-height:1.5}", CSS, "</style></head><body>",
      as.character(rapport_html()), "</body></html>"), file, useBytes = TRUE))
}

shinyApp(ui, server)
