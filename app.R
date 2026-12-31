# =============================================================================
#  simPath — Analyse des chemins sur variables observées
#  Construire un modèle en cliquant, l'estimer, l'interpréter, le comparer.
#  Aucune syntaxe : lavaan travaille en arrière-plan (voir global.R).
# =============================================================================

# Toujours recharger global.R : une session R déjà ouverte peut contenir une
# ancienne version des objets (SCENARIOS, MISSIONS…).
source("global.R", local = FALSE, encoding = "UTF-8")
source("recherche.R", local = FALSE, encoding = "UTF-8")
options(shiny.maxRequestSize = 100 * 1024^2)

# Gras et italique sans espace parasite autour : les textes portent déjà leurs
# espaces (« un », strong("modèle"), " . ») ; sans .noWS, Shiny en ajoutait
# une de part et d'autre (« ( path analysis ) », « un modèle . Ce »).
strong <- function(...) htmltools::tags$strong(..., .noWS = "outside")
em <- function(...) htmltools::tags$em(..., .noWS = "outside")

# Helpers purs : signatures de provenance et gestion des mémoires.
signature_workflow <- function(x) digest::digest(x, algo = "sha256", serialize = TRUE)
canonique_liens <- function(x, cols) {
  if (is.null(x) || !nrow(x)) return(setNames(rep(list(character()), length(cols)), cols))
  y <- x[, cols, drop = FALSE]
  y[] <- lapply(y, as.character)
  y <- y[do.call(order, y), , drop = FALSE]; rownames(y) <- NULL
  y
}
signature_modele_workflow <- function(data_id, edges, covs, variables, options) {
  signature_workflow(list(version = 1L, data_id = data_id, variables = variables,
    edges = canonique_liens(edges, c("de", "vers")),
    covs = sort(cle_cov(covs)), options = options))
}
memoriser_workflow <- function(memoires, nom, modele, limite = 5L) {
  if (!nom %in% names(memoires) && length(memoires) >= limite) memoires <- memoires[-1]
  memoires[[nom]] <- modele
  memoires
}
resultat_courant_workflow <- function(resultat, signature) {
  !is.null(resultat) && identical(attr(resultat, "workflow_signature"), signature)
}
scenario_import_workflow <- function(d, titre = "Mes données") {
  v <- names(d); n <- length(v)
  # Éviter trois boîtes alignées : sinon X→Y peut être masquée par un médiateur M.
  if (n <= 4L) {
    x <- seq(110, 850, length.out = n); y <- rep(c(120, 290), length.out = n)
  } else {
    angle <- pi + 2 * pi * (seq_len(n) - 1L) / n
    x <- 480 + 380 * cos(angle); y <- 320 + 250 * sin(angle)
  }
  vide <- data.frame(de = character(), vers = character(), stringsAsFactors = FALSE)
  list(titre = titre, histoire = "Données importées. Définissez le modèle à partir de la question de recherche, du plan d'étude et des variables mesurées.",
       vars = data.frame(nom = v, libelle = v, x = x, y = y,
         moy = vapply(d, mean, numeric(1), na.rm = TRUE), et = vapply(d, sd, numeric(1), na.rm = TRUE)),
       depart = vide, vrai = transform(vide, beta = numeric()), cov_err = COV_VIDE,
       source_import = TRUE)
}
cor_descriptive_workflow <- function(d) stats::cor(d, use = "pairwise.complete.obs")
cor_modele_workflow <- function(r) {
  if (is.null(r) || !isTRUE(r$ok) || is.null(r$diagnostic$Sigma)) return(NULL)
  stats::cov2cor(r$diagnostic$Sigma)
}


MANUEL <- "https://dcstats.org/simPath/"

# ── Dessin du diagramme en SVG ───────────────────────────────────────────
LARG <- 180; HAUT <- 64
bord <- function(x1, y1, x2, y2, w = LARG, h = HAUT) {
  # point où le segment centre→centre quitte la boîte centrée en (x1, y1)
  dx <- x2 - x1; dy <- y2 - y1
  if (dx == 0 && dy == 0) return(c(x1 + w / 2 + 4, y1))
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
# rexo    : corrélations estimées du modèle, pour les arcs entre exogènes
# ── Termes d'erreur : position automatique de chaque cercle ─────────────
# On essaie huit emplacements autour de la boîte et on garde celui qui est le
# plus loin des autres boîtes et des flèches (et qui reste dans le cadre).
R_ERR <- 24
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
  hauteur <- as.integer(ceiling(max(hauteur, max(vars$y, 0) + 90)))
  # Identifiants de marqueurs propres à chaque SVG : plusieurs diagrammes
  # coexistent dans la page, et une référence à un SVG masqué n'est pas rendue.
  uid <- paste0("m", sample.int(1e9, 1))
  pos <- setNames(lapply(seq_len(nrow(vars)), function(i) c(vars$x[i], vars$y[i])), vars$nom)
  el <- character(0)
  # Corrélations entre variables exogènes, estimées avec le modèle complet.
  exo <- setdiff(unique(edges$de), edges$vers)
  if (exo_cor && length(exo) >= 2) {
    for (i in 1:(length(exo) - 1)) for (j in (i + 1):length(exo)) {
      a <- pos[[exo[i]]]; b <- pos[[exo[j]]]
      cx <- min(a[1], b[1]) - LARG / 2 - 70; cy <- (a[2] + b[2]) / 2
      p1 <- c(a[1] - LARG / 2, a[2]); p2 <- c(b[1] - LARG / 2, b[2])
      ka <- paste(sort(c(exo[i], exo[j])), collapse = "~")
      cl <- if (is.null(hl)) "" else if (ka %in% hl$arcs) " hl-nc" else " dim"
      el <- c(el, sprintf('<path d="M%.0f,%.0f Q%.0f,%.0f %.0f,%.0f" class="pcor%s" data-de="%s" data-vers="%s" marker-start="url(#%s2)" marker-end="url(#%s)"/>',
                          p1[1], p1[2], cx, cy, p2[1], p2[2], cl, exo[i], exo[j], uid, uid))
      if (!is.null(rexo) && all(c(exo[i], exo[j]) %in% rownames(rexo)))
        el <- c(el, sprintf('<text x="%.0f" y="%.0f" class="pcoef pcorlab%s" data-de="%s" data-vers="%s">r = %s</text>', (p1[1] + 2 * cx + p2[1]) / 4 - 6,
                            (p1[2] + 2 * cy + p2[2]) / 4, sub("hl-nc", "", cl), exo[i], exo[j], fr(rexo[exo[i], exo[j]])))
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
        lab <- sprintf('<text x="%.0f" y="%.0f" class="pcoef" data-de="%s" data-vers="%s">%s%s</text>',
                       (p1[1] + p2[1]) / 2, (p1[2] + p2[2]) / 2 - 8, edges$de[i], edges$vers[i], fr(bv, if (is.null(coefs$d)) 2 else coefs$d[k]), if (sig) "" else " (ns)")
      }
    }
    if (!is.null(vrai)) classe <- paste(classe, vrai[i])
    if (!is.null(hl)) {
      ke <- paste(edges$de[i], edges$vers[i], sep = ">")
      classe <- paste(classe, if (ke %in% hl$dir) "hl-dir" else if (ke %in% hl$ind) "hl-ind" else if (ke %in% hl$nc) "hl-nc" else "dim")
      if (!ke %in% c(hl$dir, hl$ind, hl$nc)) lab <- sub('class="pcoef"', 'class="pcoef dim"', lab, fixed = TRUE)
    }
    el <- c(el, sprintf('<line x1="%.0f" y1="%.0f" x2="%.0f" y2="%.0f" class="%s" data-de="%s" data-vers="%s" style="stroke-width:%.1f" marker-end="url(#%s)"/>',
                        p1[1], p1[2], p2[1], p2[2], classe, edges$de[i], edges$vers[i], larg, uid))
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
      el <- c(el, sprintf('<path d="%s" class="pcov%s" data-a="%s" data-b="%s" marker-start="url(#%s2)" marker-end="url(#%s2)"/>', d, cl, covs$a[k], covs$b[k], uid, uid))
      if (clic_err) el <- c(el, sprintf('<path d="%s" class="pcov-hit" data-a="%s" data-b="%s"><title>Cliquer pour retirer cette corrélation d\'erreurs</title></path>',
                                        d, covs$a[k], covs$b[k]))
      if (!is.null(covs$r) && !is.na(covs$r[k])) {
        lp <- (p1 + 2 * cpt + p2) / 4
        el <- c(el, sprintf('<text x="%.0f" y="%.0f" class="pcoef pcovlab%s" data-a="%s" data-b="%s">r = %s%s</text>', lp[1], lp[2],
                            if (!is.null(hl) && !ka %in% hl$arcs) " dim" else "", covs$a[k], covs$b[k], fr(covs$r[k]),
                            if (!is.null(covs$p) && !is.na(covs$p[k]) && covs$p[k] >= .05) " (ns)" else ""))
      }
    }
    for (v in endo) {
      cc <- pe[[v]]; b <- pos[[v]]
      p2 <- bord(b[1], b[2], cc[1], cc[2]); u <- (p2 - cc) / sqrt(sum((p2 - cc)^2)); p1 <- cc + u * R_ERR
      val <- if (!is.null(erreurs) && v %in% names(erreurs) && !is.na(erreurs[[v]])) fr(erreurs[[v]]) else "e"
      cl <- if (!is.null(hl)) " dim" else ""
      el <- c(el, sprintf('<line x1="%.0f" y1="%.0f" x2="%.0f" y2="%.0f" class="perr-fl%s" data-var="%s" marker-end="url(#%s)"/>', p1[1], p1[2], p2[1], p2[2], cl, v, uid),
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
    el <- c(el, sprintf('<g class="pnode%s" data-var="%s" data-x="%.0f" data-y="%.0f"><rect x="%.0f" y="%.0f" width="%d" height="%d" rx="8"/><text x="%.0f" y="%.0f" class="plab">%s</text>%s%s</g>',
                        cls, v, x, y, x - LARG / 2, y - HAUT / 2, LARG, HAUT, x, y0, txt, r2t,
                        if (interactif && !fantome) '<title>Cliquez pour créer une flèche; maintenez et glissez pour déplacer cette variable.</title>' else ''))
  }
  HTML(sprintf(
    '<svg viewBox="-60 0 1060 %d" class="pdiag%s" xmlns="http://www.w3.org/2000/svg">
     <defs><marker id="%s" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="#34495e"/></marker>
     <marker id="%s2" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="7" markerHeight="7" orient="auto-start-reverse"><path d="M0,0 L10,5 L0,10 z" fill="#8a949c"/></marker></defs>
     %s</svg>', hauteur, if (interactif) " pdiag-editable" else "", uid, uid, paste(el, collapse = "\n")))
}

CSS <- "
/* Barre de navigation et panneau latéral collants : le panneau défile dans son
   propre cadre, la page (diagramme et résultats) reste là où on la regarde. */
.navbar {position:sticky; top:0; z-index:1030;}
@media (min-width: 768px) {
  .bslib-sidebar-layout {overflow:visible !important;}
  .bslib-sidebar-layout > .sidebar {position:sticky; top:calc(var(--nav-h, 76px) + .5rem); align-self:start;
    max-height:calc(100vh - var(--nav-h, 76px) - 1rem); overflow-y:auto; overscroll-behavior:contain;}
  .bslib-sidebar-layout > .sidebar > .sidebar-content {overflow:visible;}
}
.pdiag {width:100%; height:auto; background:#fbfcfd; border:1px solid #e3e8ee; border-radius:8px;}
.pnode rect {fill:#eaf2fb; stroke:#2c7fb8; stroke-width:2;}
.pnode.clic {cursor:pointer;}
/* Un appui court garde le clic; un déplacement maintenu repositionne la boîte. */
.pdiag-editable .pnode.clic {touch-action:none; user-select:none; -webkit-user-select:none;}
.pdiag-editable .pnode.clic.en-deplacement rect {fill:#fff0d4; stroke:#d95f02; stroke-width:3;}
.pnode.clic:hover rect {fill:#d6e8f7;}
.pnode.sel rect {fill:#fde9d9; stroke:#d95f02; stroke-width:4;}
.plab {font-size:19px; font-weight:600; text-anchor:middle; fill:#173d61; pointer-events:none;}
.pr2 {font-size:17px; text-anchor:middle; fill:#1b9e77; pointer-events:none;}
.parrow {stroke:#34495e;}
.parrow.pos {stroke:#2c7fb8;} .parrow.neg {stroke:#c0392b;}
.parrow.ns {stroke-dasharray:7 5; opacity:.65;}
.parrow.juste {stroke:#1b9e77;} .parrow.superflue {stroke:#d95f02; stroke-dasharray:7 5;}
.parrow.manquante {stroke:#c0392b; stroke-dasharray:3 4;}
.parrow.distincte {stroke:#7b3fa0 !important; stroke-width:5px !important; stroke-dasharray:none !important;}
.leg-distincte {color:#7b3fa0; font-weight:700;}
.cmp-diag {width:100%; max-width:820px; margin:0 auto;}
#coefs, #rep_param, #rep_ind {overflow-x:auto;}
#rep_param td:not(:first-child), #rep_param th:not(:first-child), #rep_ind td:not(:first-child), #rep_ind th:not(:first-child) {text-align:right;}
/* Suppression accessible sur le trait ET sur le coefficient, y compris après déplacement. */
.parrow-hit {stroke:transparent; stroke-width:24; pointer-events:stroke; cursor:pointer;}
.parrow-hit:hover {stroke:rgba(192,57,43,.18);}
.pdiag-editable line.parrow[data-de][data-vers] {cursor:pointer; pointer-events:stroke;}
.pdiag-editable text.pcoef[data-de][data-vers] {cursor:pointer; pointer-events:all;}
.pdiag-editable text.pcoef[data-de][data-vers]:hover {fill:#c0392b;}
.perr circle {fill:#ffffff; stroke:#6b7a88; stroke-width:1.8;}
.perr-txt {font-size:16px; text-anchor:middle; fill:#45596b; pointer-events:none;}
.perr-fl {stroke:#6b7a88; stroke-width:2;}
.perr.clic-err {cursor:pointer;} .perr.clic-err circle {stroke:#7b3fa0; stroke-width:2.4;}
.perr.clic-err:hover circle {fill:#f3eaf8;} .perr.sel circle {fill:#e8d5f2; stroke:#7b3fa0; stroke-width:4;}
.perr.dim, .perr-fl.dim {opacity:.25;}
.pcov {fill:none; stroke:#7b3fa0; stroke-width:2.4;}
.pcov.dim {opacity:.15;} .pcov.hl-nc {stroke:#e08214; stroke-width:3.5;}
.pcov.juste {stroke:#1b9e77;} .pcov.superflue {stroke:#d95f02; stroke-dasharray:7 5;} .pcov.manquante {stroke:#c0392b; stroke-dasharray:3 4;}
.pcov-hit {fill:none; stroke:transparent; stroke-width:16; cursor:pointer;} .pcov-hit:hover {stroke:rgba(192,57,43,.18);}
.pcovlab {font-size:17px; fill:#7b3fa0;}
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
.pcorlab {font-size:17px; fill:#6b747c;}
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
function spHauteurNav() {
  var n = document.querySelector('.navbar');
  if (n) document.documentElement.style.setProperty('--nav-h', n.getBoundingClientRect().height + 'px');
}
$(window).on('load resize', spHauteurNav); $(document).on('shiny:connected', spHauteurNav);
$(document).on('click', '.pnode.clic', function() {
  var v = $(this).attr('data-var');
  // La fin d'un déplacement génère aussi un clic : ne pas créer de flèche.
  if (window.spIgnorerClic && window.spIgnorerClic.variable === v &&
      Date.now() < window.spIgnorerClic.jusqua) {
    window.spIgnorerClic = null;
    return;
  }
  if (!window.pSel) { window.pSel = v; $(this).addClass('sel'); }
  else if (window.pSel === v) { window.pSel = null; $('.pnode').removeClass('sel'); }
  else { Shiny.setInputValue('fleche_clic', {de: window.pSel, vers: v, n: Math.random()}, {priority: 'event'});
         window.pSel = null; $('.pnode').removeClass('sel'); }
});

// === Déplacement des boîtes sur le diagramme principal ===
// Coordonnées réelles du SVG : indépendantes du zoom et de la largeur de la page.
var spGlissement = null;
function spPointSVG(svg, ev) {
  var matrix = svg.getScreenCTM();
  if (!matrix) return null;
  var pt = svg.createSVGPoint();
  pt.x = ev.clientX; pt.y = ev.clientY;
  return pt.matrixTransform(matrix.inverse());
}
function spLimiter(x, min, max) { return Math.max(min, Math.min(max, x)); }
function spCentreBord(a, b) {
  var dx = b.x - a.x, dy = b.y - a.y;
  if (dx === 0 && dy === 0) return {x:a.x+94,y:a.y};
  var t = Math.min(dx !== 0 ? 94 / Math.abs(dx) : Infinity,
                   dy !== 0 ? 36 / Math.abs(dy) : Infinity);
  return {x:a.x + t*dx, y:a.y + t*dy};
}
function spPositionsNoeuds(svg, modif) {
  var p = {};
  svg.querySelectorAll('.pnode[data-var]').forEach(function(el) {
    p[el.dataset.var] = {x:Number(el.dataset.x), y:Number(el.dataset.y)};
  });
  if (modif) p[modif.variable] = {x:modif.x, y:modif.y};
  return p;
}
function spPositionErreur(svg, v, modif) {
  var nodes = svg.querySelectorAll('g.perr[data-var]');
  for (var k=0; k<nodes.length; k++) {
    if (nodes[k].dataset.var !== v) continue;
    var c = nodes[k].querySelector('circle');
    if (!c) return null;
    var x = Number(c.getAttribute('cx')), y = Number(c.getAttribute('cy'));
    if (modif && modif.variable === v) {
      x += modif.x - modif.ancienX;
      y += modif.y - modif.ancienY;
    }
    return {x:x, y:y};
  }
  return null;
}
function spRafraichirFleches(svg, modif) {
  var pos = spPositionsNoeuds(svg, modif);
  svg.querySelectorAll('line.parrow[data-de], line.parrow-hit[data-de]').forEach(function(el) {
    var a = pos[el.dataset.de], b = pos[el.dataset.vers];
    if (!a || !b) return;
    var p1 = spCentreBord(a,b), p2 = spCentreBord(b,a);
    el.setAttribute('x1',p1.x); el.setAttribute('y1',p1.y);
    el.setAttribute('x2',p2.x); el.setAttribute('y2',p2.y);
  });
  svg.querySelectorAll('text.pcoef[data-de]:not(.pcorlab)').forEach(function(el) {
    var a=pos[el.dataset.de], b=pos[el.dataset.vers];
    if (!a || !b) return;
    var p1=spCentreBord(a,b), p2=spCentreBord(b,a);
    el.setAttribute('x',(p1.x+p2.x)/2); el.setAttribute('y',(p1.y+p2.y)/2-8);
  });
  svg.querySelectorAll('path.pcor[data-de], text.pcorlab[data-de]').forEach(function(el) {
    var a=pos[el.dataset.de], b=pos[el.dataset.vers];
    if (!a || !b) return;
    var cx=Math.min(a.x,b.x)-160, cy=(a.y+b.y)/2;
    var p1={x:a.x-90,y:a.y}, p2={x:b.x-90,y:b.y};
    if (el.classList.contains('pcorlab')) {
      el.setAttribute('x',(p1.x+2*cx+p2.x)/4-6);
      el.setAttribute('y',(p1.y+2*cy+p2.y)/4);
    } else {
      el.setAttribute('d','M'+p1.x+','+p1.y+' Q'+cx+','+cy+' '+p2.x+','+p2.y);
    }
  });
  // La boîte et son cercle d'erreur se déplacent ensemble pendant le geste.
  // Au lâcher, R recalcule les positions optimales des erreurs et des arcs.
  if (modif) {
    var dx=modif.x-modif.ancienX, dy=modif.y-modif.ancienY;
    svg.querySelectorAll('g.perr[data-var], line.perr-fl[data-var]').forEach(function(el) {
      if (el.dataset.var===modif.variable)
        el.setAttribute('transform','translate('+dx+' '+dy+')');
    });
  }
  svg.querySelectorAll('path.pcov[data-a], path.pcov-hit[data-a], text.pcovlab[data-a]').forEach(function(el) {
    var a=spPositionErreur(svg,el.dataset.a,modif);
    var b=spPositionErreur(svg,el.dataset.b,modif);
    if (!a || !b) return;
    var mx=(a.x+b.x)/2, my=(a.y+b.y)/2;
    var dx=b.x-a.x, dy=b.y-a.y, len=Math.max(Math.hypot(dx,dy),1);
    var nx=-dy/len, ny=dx/len, centre={x:500,y:svg.viewBox.baseVal.height/2};
    if (nx*(mx-centre.x)+ny*(my-centre.y)<0) {nx=-nx;ny=-ny;}
    var dist=Math.max(45,0.3*len), cx=mx+nx*dist, cy=my+ny*dist;
    var d1=Math.max(Math.hypot(cx-a.x,cy-a.y),1), d2=Math.max(Math.hypot(cx-b.x,cy-b.y),1);
    var p1={x:a.x+(cx-a.x)/d1*26,y:a.y+(cy-a.y)/d1*26};
    var p2={x:b.x+(cx-b.x)/d2*26,y:b.y+(cy-b.y)/d2*26};
    if (el.classList.contains('pcovlab')) {
      el.setAttribute('x',(p1.x+2*cx+p2.x)/4);
      el.setAttribute('y',(p1.y+2*cy+p2.y)/4);
    } else {
      el.setAttribute('d','M'+p1.x+','+p1.y+' Q'+cx+','+cy+' '+p2.x+','+p2.y);
    }
  });
}
$(document).on('pointerdown', 'svg.pdiag-editable .pnode.clic', function(ev) {
  if (ev.button !== 0 || spGlissement) return;
  var svg = this.closest('svg.pdiag-editable'), pt = spPointSVG(svg,ev);
  if (!pt) return;
  spGlissement = {node:this, svg:svg, pointerId:ev.pointerId,
    variable:this.dataset.var, ancienX:Number(this.dataset.x), ancienY:Number(this.dataset.y),
    debutX:pt.x, debutY:pt.y, clientX:ev.clientX, clientY:ev.clientY,
    x:Number(this.dataset.x), y:Number(this.dataset.y), bouge:false};
  try { this.setPointerCapture(ev.pointerId); } catch(err) {}
});
document.addEventListener('pointermove', function(ev) {
  var g=spGlissement;
  if (!g || ev.pointerId !== g.pointerId) return;
  if (!document.contains(g.node)) {spGlissement=null;return;}
  if (!g.bouge && Math.hypot(ev.clientX-g.clientX,ev.clientY-g.clientY)<7) return;
  var pt=spPointSVG(g.svg,ev);
  if (!pt) return;
  if (!g.bouge) {
    g.bouge=true;
    window.pSel=null;
    g.svg.querySelectorAll('.pnode.sel').forEach(function(n){n.classList.remove('sel');});
    g.node.classList.add('en-deplacement');
  }
  ev.preventDefault();
  var h=g.svg.viewBox.baseVal.height;
  g.x=spLimiter(Math.round(g.ancienX+pt.x-g.debutX),38,902);
  g.y=spLimiter(Math.round(g.ancienY+pt.y-g.debutY),40,h-90);
  g.node.setAttribute('transform','translate('+(g.x-g.ancienX)+' '+(g.y-g.ancienY)+')');
  spRafraichirFleches(g.svg,g);
}, {passive:false});
function spTerminerGlissement(ev, annuler) {
  var g=spGlissement;
  if (!g || ev.pointerId !== g.pointerId) return;
  spGlissement=null;
  try {g.node.releasePointerCapture(g.pointerId);} catch(err) {}
  if (!g.bouge) return; // Laisser les clics courts créer les flèches.
  g.node.classList.remove('en-deplacement');
  window.spIgnorerClic={variable:g.variable,jusqua:Date.now()+180};
  if (annuler) {
    g.node.removeAttribute('transform');
    g.svg.querySelectorAll('g.perr[data-var], line.perr-fl[data-var]').forEach(function(el) {
      if (el.dataset.var===g.variable) el.removeAttribute('transform');
    });
    spRafraichirFleches(g.svg,null);
    return;
  }
  if (g.x===g.ancienX && g.y===g.ancienY) return;
  Shiny.setInputValue('deplacer_variable',{variable:g.variable,x:g.x,y:g.y,n:Math.random()},
                      {priority:'event'});
}
// Détecter aussi les clics sur les flèches par leurs coordonnées SVG.
// Dans certains navigateurs, un trait transparent ou un coefficient de SVG
// ne produit pas de clic sur son élément exact : pointerup reste fiable.
function spDistanceSegment(px,py,x1,y1,x2,y2) {
  var dx=x2-x1, dy=y2-y1, d2=dx*dx+dy*dy;
  var t=d2===0 ? 0 : spLimiter(((px-x1)*dx+(py-y1)*dy)/d2,0,1);
  return Math.hypot(px-x1-t*dx,py-y1-t*dy);
}
function spTrouverFleche(svg, ev) {
  var pt=spPointSVG(svg,ev);
  if (!pt) return null;
  var cible=ev.target;
  if (cible && cible.closest && cible.closest('.pnode, .perr, .perr-fl, .pcov, .pcov-hit, .pcovlab, .pcor, .pcorlab'))
    return null;
  // Si le navigateur reconnaît le trait ou son coefficient, utiliser
  // directement ses deux identifiants : aucun risque de prendre l'arc voisin.
  var exact=cible && cible.closest ? cible.closest('line.parrow-hit[data-de][data-vers], line.parrow[data-de][data-vers], text.pcoef[data-de][data-vers]:not(.pcorlab)') : null;
  if (exact && svg.contains(exact))
    return {de:exact.dataset.de,vers:exact.dataset.vers};
  // Certains moteurs SVG rapportent le conteneur même lorsque le clic se
  // trouve exactement sur le coefficient. Tester donc aussi les boîtes de texte.
  var labels=svg.querySelectorAll('text.pcoef[data-de][data-vers]:not(.pcorlab)');
  for (var i=0;i<labels.length;i++) {
    var bb;
    try { bb=labels[i].getBBox(); } catch(err) { continue; }
    if (pt.x>=bb.x-5 && pt.x<=bb.x+bb.width+5 && pt.y>=bb.y-5 && pt.y<=bb.y+bb.height+5)
      return {de:labels[i].dataset.de,vers:labels[i].dataset.vers};
  }
  // Enfin, tester géométriquement la distance aux segments dirigés. Un seuil
  // de 14 unités SVG tolère le redimensionnement du diagramme.
  var lines=svg.querySelectorAll('line.parrow-hit[data-de][data-vers]');
  var meilleur=null, distance=14;
  for (var j=0;j<lines.length;j++) {
    var ln=lines[j];
    var d=spDistanceSegment(pt.x,pt.y,Number(ln.getAttribute('x1')),Number(ln.getAttribute('y1')),
                            Number(ln.getAttribute('x2')),Number(ln.getAttribute('y2')));
    if (d<distance) {distance=d;meilleur={de:ln.dataset.de,vers:ln.dataset.vers};}
  }
  return meilleur;
}
document.addEventListener('pointerup',function(ev){
  var vientGlisser=!!(spGlissement && spGlissement.pointerId===ev.pointerId && spGlissement.bouge);
  spTerminerGlissement(ev,false);
  if (vientGlisser || ev.button!==0) return;
  var cible=ev.target, svg=cible && cible.closest ? cible.closest('svg.pdiag-editable') : null;
  if (!svg) return;
  var a=spTrouverFleche(svg,ev);
  if (!a || !a.de || !a.vers) return;
  window.pSel=null;
  svg.querySelectorAll('.pnode.sel').forEach(function(n){n.classList.remove('sel');});
  // Même circuit Shiny que l'ajout d'une flèche, mais action explicite :
  // retirer est idempotent, même si l'utilisateur double-clique.
  Shiny.setInputValue('fleche_clic', {de:a.de,vers:a.vers,action:'supprimer',n:Math.random()}, {priority:'event'});
});
document.addEventListener('pointercancel',function(ev){spTerminerGlissement(ev,true);});

Shiny.addCustomMessageHandler('defiler', function(id) {
  var el = document.getElementById(id); if (el) el.scrollIntoView({behavior: 'smooth', block: 'start'});
});
// Une sélection en attente ne doit pas être réutilisée après l'import de nouvelles variables.
Shiny.addCustomMessageHandler('simpath_reinitialiser_selection', function() {
   window.pSel = null;
   window.eSel = null;
   spGlissement = null;
   window.spIgnorerClic = null;
   $('.pnode, .perr').removeClass('sel');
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
// Le retrait des flèches est traité dans le gestionnaire pointerup ci-dessus.
// Les clics sur les boîtes restent gérés par le gestionnaire .pnode.clic.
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
                sur une flèche pour la retirer. Maintenez le bouton sur une variable et glissez-la
                 pour la déplacer : la disposition change, mais pas les estimations."),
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
                 des observations synthétiques reproduisent leurs matrices. Certaines analyses fondées sur ces moments sont reproductibles sous les mêmes conventions; ces observations ne sont pas les données individuelles originales.
                 Aucune vérité n'y est connue : ", strong("La vérité"), " y devient le modèle de l'auteur.")),
      h4("Trois règles du jeu"),
      tags$ul(
        tags$li("Le modèle reste ", strong("sans cycle dirigé"), " : pas de boucle (A → B → A). L'application
                 refuse une flèche qui en créerait une."),
        tags$li("Toutes les variables mesurées font partie du modèle. Une variable sans flèche
                 est supposée non corrélée aux autres : l'oublier coûte en ajustement. Pour simuler
                 une étude qui n'aurait pas mesuré une variable, décochez-la dans ",
                em("Variables mesurées"), "."),
        tags$li("Les variables exogènes qui ne reçoivent aucune flèche et en émettent au moins une sont laissées libres de
                 covarier : arc gris pointillé. Cette règle n'inclut pas les variables complètement isolées.")),
      div(class = "alert alert-info", "Un bon ajustement ne prouve pas la causalité : des modèles
          différents peuvent reproduire exactement les mêmes corrélations (onglet ",
          strong("Comparer"), ").")
    )),

  nav_panel("Construire et évaluer", value = "construire",
    layout_sidebar(fillable = FALSE,
      sidebar = sidebar(width = 330,
        radioButtons("origine", "Origine des données", c("Scénarios pédagogiques" = "simulation", "Mes données (CSV)" = "import"), "simulation"),
        conditionalPanel("input.origine === 'simulation'",
          selectInput("scen", "Scénario", setNames(names(SCENARIOS), sapply(SCENARIOS, `[[`, "titre"))),
          conditionalPanel(sprintf("[%s].indexOf(input.scen) < 0", PUB_JS),
            sliderInput("n", "Taille de l'échantillon", 50, 2000, 400, 1, sep = " "),
            numericInput("graine", "Graine des données", 2026, 1, 99999),
            actionButton("regen", "Appliquer N et graine", class = "btn-outline-primary w-100"),
            actionButton("nouveau_tirage", "Tirer un nouvel échantillon", icon = icon("dice"), class = "btn-outline-primary w-100 mt-2")),
          conditionalPanel(sprintf("[%s].indexOf(input.scen) >= 0", PUB_JS), uiOutput("info_publie"))),
        conditionalPanel("input.origine === 'import'",
          fileInput("csv_donnees", "Données numériques (CSV, 50 Mo maximum)", accept = c(".csv", ".txt")),
          selectInput("csv_sep", "Séparateur", c("Point-virgule" = ";", "Virgule" = ",", "Tabulation" = "\t")),
          selectInput("csv_dec", "Décimales", c("Virgule" = ",", "Point" = ".")),
          actionButton("appliquer_import", "Importer les données", class = "btn-primary w-100"),
          uiOutput("ui_echelles"),
          p(class = "small text-muted", "Une ligne par observation, une colonne numérique par variable, au plus 12 variables. Retirez les identifiants. Les accents et espaces des noms sont normalisés, avec indication des changements.")),
        tags$details(class = "mt-2", tags$summary("Restaurer un dossier (ZIP)"),
          fileInput("projet_zip", "Dossier reproductible simPath (ZIP, 100 Mo maximum)", accept = ".zip"),
          actionButton("restaurer_projet", "Restaurer le dossier", class = "btn-outline-primary w-100")),
        uiOutput("etat_donnees"),
        uiOutput("ui_import_fleche"),
        tags$details(class = "mt-2", tags$summary("Options d'estimation"),
          selectInput("estimateur", "Estimateur", c("ML" = "ML", "MLR (erreurs-types et test robustes)" = "MLR"), "ML"),
          selectInput("manquants", "Valeurs manquantes", c("Supprimer les cas incomplets" = "listwise", "Maximum de vraisemblance (FIML)" = "fiml"), "listwise"),
          p(class = "small text-muted", "Modèles linéaires, variables continues, observations indépendantes. FIML demande notamment une hypothèse MAR conditionnelle au modèle.")),
        hr(),
        strong("Modifier le modèle"),
        div(class = "d-grid gap-2 mt-2",
          actionButton("m_depart", "Modèle de départ du scénario", class = "btn-sm btn-outline-primary"),
          actionButton("m_sature", "Modèle saturé (toutes les flèches)", class = "btn-sm btn-outline-primary"),
          actionButton("m_vide", "Effacer toutes les flèches", class = "btn-sm btn-outline-primary"),
          actionButton("annuler", "Annuler la dernière modification", icon = icon("rotate-left"), class = "btn-sm btn-outline-secondary"),
          actionButton("positions_depart", "Replacer les variables", class = "btn-sm btn-outline-secondary")),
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
               " Deux clics successifs créent une flèche (cause → effet). Maintenez le bouton sur une variable et glissez-la pour la déplacer. Cliquez sur une flèche pour la retirer.")),
      # Résultats regroupés en onglets, juste sous le diagramme : on voit
      # l'effet d'une modification sans faire défiler la page.
      div(id = "carte_res", navset_card_tab(id = "res_onglets", selected = "ajust",
        nav_panel("Données", value = "donnees",
          p(class = "small text-muted", "Le point de départ : ce que le modèle doit reproduire. Seules les variables mesurées sont affichées."),
          layout_columns(col_widths = c(7, 5),
            div(strong("Corrélations observées"), tableOutput("cor_obs")),
            div(strong("Statistiques descriptives"), tableOutput("desc")))),
        nav_panel("Ajustement et coefficients", value = "ajust",
          # Ajustement en haut, coefficients en pleine largeur dessous : les noms de
          # chemins et les intervalles tiennent sur une ligne.
          div(style = "max-width:820px;", h5("Ajustement global"), uiOutput("ajustement")),
          h5(class = "mt-4", "Coefficients"), tableOutput("coefs"), uiOutput("lect_coefs")),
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
        numericInput("graine_boot", "Graine du bootstrap", 2026, 1, 99999),
        actionButton("go_eff", "Calculer les intervalles (bootstrap)", class = "btn-primary w-100"),
        p(class = "small text-muted mt-2", "Les effets s'affichent dès qu'un modèle est estimé. Le bouton ajoute
          leurs intervalles à 95 % par bootstrap percentile, calculés sur le modèle actuellement affiché dans Construire et évaluer.")),
      uiOutput("etat_eff"),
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
          emboîtés au sens de leurs contraintes complètes, estimés sur les mêmes données avec des options compatibles.")),
      card(card_header("Modèles mémorisés"), tableOutput("tab_memo"), uiOutput("lect_memo")),
      card(card_header("Comparaison de deux modèles"), uiOutput("cmp_res"),
           uiOutput("cmp_legende"),
           div(class = "cmp-diag", uiOutput("cmp_d1")), div(class = "cmp-diag", uiOutput("cmp_d2"))),
      card(card_header("Modèles équivalents : une leçon de prudence"),
           p("Dans le scénario courant, inversez une flèche entre deux variables sans autre lien
              (par exemple la première flèche d'une chaîne, quand elle part d'une variable exogène vers
              une variable qui n'a pas d'autre cause). Mémorisez les versions et
              demandez au comparateur d'examiner leurs contraintes complètes. Remplacer une covariance
              exogène par une seule flèche n'assure pas l'équivalence, notamment dans un bloc de trois
              variables exogènes ou plus. Un même χ² avec les mêmes degrés de liberté sur un échantillon
              ne prouve pas à lui seul l'équivalence générale. L'application examine les contraintes
              complètes; lorsqu'elles sont équivalentes, l'ajustement ne permet pas de choisir
              une interprétation causale. Le plan de recherche et la théorie restent nécessaires."))
    )),

  nav_panel("Répliquer l'étude", value = "repliquer",
    layout_sidebar(fillable = FALSE,
      sidebar = sidebar(width = 320,
        uiOutput("rep_intro"),
        sliderInput("rep_n", "Taille de chaque échantillon", 50, 2000, 400, 50, sep = " "),
        radioButtons("rep_R", "Nombre de réplications", c("100" = 100, "200" = 200, "500" = 500), 200, inline = TRUE),
        numericInput("graine_rep", "Graine des réplications", 2026, 1, 99999),
        actionButton("go_rep", "Lancer les réplications", icon = icon("repeat"), class = "btn-primary w-100"),
        p(class = "small text-muted mt-2", "Essayez votre modèle de départ avec N = 100, puis avec N = 2 000.
          Faites de même avec une variable décochée.")),
      uiOutput("etat_rep"),
      card(card_header("Fréquences d'ajustement sur les réplications valides"), uiOutput("rep_tab")),
      card(card_header("Les coefficients de votre modèle d'une réplication à l'autre"),
           plotOutput("rep_plot", height = "auto"), uiOutput("rep_lect")),
      card(card_header("Précision, couverture et taux de rejet des chemins"),
           checkboxInput("rep_details", "Afficher les détails techniques (b, biais, erreurs Monte-Carlo, échecs)", FALSE),
           tableOutput("rep_param"),
           p(class = "small text-muted", "Rejet de H₀ : proportion des réplications où le chemin est significatif à 5 %. C'est la puissance si la cible est différente de zéro, et l'erreur de première espèce si la cible vaut zéro. Couverture : proportion des IC à 95 % qui contiennent la cible (idéalement près de 0,95).")),
      card(card_header("Effets indirects dans les réplications"), tableOutput("rep_ind"), uiOutput("rep_ind_methode"))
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
      downloadButton("dl_dossier", "Télécharger le dossier reproductible (ZIP)", class = "ms-2"),
      hr(), h4("Journal des décisions"),
      textAreaInput("decision_note", "Question, justification ou décision à consigner", width = "100%", rows = 3,
                    placeholder = "Précisez ce qui était prévu, ce qui a changé et pourquoi."),
      actionButton("consigner_decision", "Consigner la décision", class = "btn-outline-primary"),
      tableOutput("journal_decisions"),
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

  import_cache <- reactiveVal(NULL)
  donnees_appliquees <- reactiveVal(NULL)
  decisions <- reactiveVal(data.frame(date = character(), decision = character(), data_id = character(), model_id = character(), stringsAsFactors = FALSE))
  import_mode <- reactive(identical(input$origine, "import"))
  sc <- reactive({
    if (import_mode()) { x <- import_cache(); validate(need(!is.null(x), "Importez un fichier CSV ou restaurez un dossier pour commencer.")); x$scenario }
    else SCENARIOS[[input$scen]]
  })
  pub <- reactive(!import_mode() && !is.null(sc()$publie))
  options_estimation <- reactive(list(estimator = input$estimateur, missing = input$manquants))
  appliquer_jeu <- function(d, meta) {
    meta$n <- nrow(d); meta$variables <- names(d); meta$data_id <- empreinte_donnees_simpath(d)
    meta$applied_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
    donnees_appliquees(list(data = d, meta = meta))
  }
  appliquer_simulation <- function(graine = input$graine) {
    req(!import_mode(), input$scen %in% names(SCENARIOS))
    validate(need(length(graine) == 1L && is.finite(graine) && graine >= 1 && graine <= 99999,
                  "Saisissez une graine entière comprise entre 1 et 99 999."))
    d <- simuler_donnees(input$scen, input$n, as.integer(graine))
    appliquer_jeu(d, list(origin = if (pub()) "published_matrix" else "simulation", scenario_id = input$scen,
                         scenario_title = sc()$titre, seed = if (pub()) 1L else as.integer(graine)))
  }
  observeEvent(input$regen, { appliquer_simulation(); etiquette("Données appliquées") })
  observeEvent(input$nouveau_tirage, {
    req(!import_mode(), !pub())
    x <- donnees_appliquees(); ancien <- if (is.null(x)) input$graine else x$meta$seed
    g <- sample.int(99999L, 1L); while (identical(as.integer(g), as.integer(ancien))) g <- sample.int(99999L, 1L)
    updateNumericInput(session, "graine", value = g)
    appliquer_simulation(g); etiquette("Nouvel échantillon")
  })
  observeEvent(input$appliquer_import, {
    req(input$csv_donnees)
    x <- importer_csv_simpath(input$csv_donnees$datapath, sep = input$csv_sep, dec = input$csv_dec)
    if (!isTRUE(x$ok)) { showNotification(x$message, type = "error", duration = NULL); return() }
    meta <- x$metadata; meta$origin <- "import"; meta$filename <- input$csv_donnees$name
    meta$scenario_id <- "import"; meta$scenario_title <- "Mes données"; meta$seed <- NA_integer_
    import_cache(list(data = x$data, metadata = meta, scenario = scenario_import_workflow(x$data)))
    showNotification(x$message, type = "message", duration = 8)
  })
  # Échelles très différentes : proposer un changement d'unité (puissance de 10)
  output$ui_echelles <- renderUI({
    x <- import_cache(); if (is.null(x)) return(NULL)
    de <- diagnostic_echelles(x$data)
    if (!de$probleme || !length(de$diviseurs)) return(NULL)
    div(class = "alert alert-warning small mt-2",
      strong("Échelles très différentes. "),
      sprintf("La variance de %s vaut environ %s fois celle de %s : l'estimation risque d'échouer (erreurs-types indisponibles). ",
              de$plus_grande, formatC(signif(de$ratio, 2), format = "fg", big.mark = "\u00a0"), de$plus_petite),
      paste0("Proposition : ", texte_diviseurs(de$diviseurs), ". Les β, le χ² et les R² ne changent pas."),
      actionButton("reechelonner", "Changer ces unités", icon = icon("ruler"), class = "btn-sm btn-warning w-100 mt-2"))
  })
  observeEvent(input$reechelonner, {
    x <- import_cache(); req(x)
    de <- diagnostic_echelles(x$data); req(length(de$diviseurs))
    d <- x$data
    for (v in names(de$diviseurs)) d[[v]] <- d[[v]] / de$diviseurs[[v]]
    meta <- x$metadata
    meta$data_id <- empreinte_donnees_simpath(d)
    meta$rescaling <- c(meta$rescaling, as.list(de$diviseurs))
    scn <- x$scenario
    # Le changement d'unités ne doit pas effacer la disposition choisie.
    scn$vars <- vars_diagramme()
    scn$vars$moy <- vapply(d[scn$vars$nom], mean, numeric(1), na.rm = TRUE)
    scn$vars$et <- vapply(d[scn$vars$nom], stats::sd, numeric(1), na.rm = TRUE)
    note <- sprintf("Changement d'unité avant l'analyse (rapport des variances ≈ %s) : %s.",
                    formatC(signif(de$ratio, 2), format = "fg", big.mark = "\u00a0"), texte_diviseurs(de$diviseurs))
    import_cache(list(data = d, metadata = meta, scenario = scn,
                      garder = list(edges = edges(), covs = covs(), decisions = decisions()), note = note))
    showNotification(paste(note, "Le modèle est conservé et réestimé."), type = "message", duration = 10)
  })
  observeEvent(input$restaurer_projet, {
    req(input$projet_zip)
    x <- importer_projet_simpath(input$projet_zip$datapath)
    if (!isTRUE(x$ok)) { showNotification(x$message, type = "error", duration = NULL); return() }
    a <- x$analyse
    meta <- a$data_meta; meta$source_origin <- meta$origin; meta$origin <- "import"; meta$scenario_id <- "import"
    scenario <- a$scenario
    if (!is.list(scenario) || is.null(scenario$vars) || !setequal(scenario$vars$nom, names(a$data)))
      scenario <- scenario_import_workflow(a$data, "Dossier restauré")
    vide_import <- data.frame(de = character(), vers = character(), stringsAsFactors = FALSE)
    scenario$depart <- vide_import; scenario$vrai <- transform(vide_import, beta = numeric())
    scenario$cov_err <- COV_VIDE
    scenario$source_import <- TRUE
    import_cache(list(data = a$data, metadata = meta, scenario = scenario, restore = a))
    updateRadioButtons(session, "origine", selected = "import")
    showNotification("Données, modèle, options et décisions restaurés. Les résultats sont recalculés; les effets doivent être relancés. Les anciennes mémoires restent dans le dossier et ne sont pas rechargées dans Comparer.", duration = 12)
  })
  output$etat_donnees <- renderUI({
    x <- donnees_appliquees(); if (is.null(x)) return(NULL)
    attendu <- if (import_mode()) "import" else input$scen
    if (!identical(x$meta$scenario_id, attendu)) return(NULL)
    pending <- !import_mode() && !pub() && (!identical(as.integer(input$n), as.integer(x$meta$n)) ||
                !identical(as.integer(input$graine), as.integer(x$meta$seed)))
    tagList(
      p(class = "small mt-2", sprintf("Données appliquées : N = %d, %d variables%s. Identifiant %s.", nrow(x$data), ncol(x$data),
        if (identical(x$meta$origin, "simulation")) paste0(", graine ", x$meta$seed) else "", substr(x$meta$data_id, 1, 10))),
      if (pending) div(class = "alert alert-warning small", "N ou graine modifiés, non appliqués. Les résultats utilisent encore les données ci-dessus. Cliquez Appliquer N et graine."))
  })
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
  output$banniere_pub <- renderUI({
    if (import_mode()) return(div(class = "alert alert-info", "Vos données n'ont pas de modèle générateur connu dans simPath. La qualité d'une analyse se défend par les hypothèses, le plan d'étude, les diagnostics et la reproductibilité."))
    req(pub())
    div(class = "alert alert-info", strong("Étude publiée : "), "aucune vérité n'est connue. Cet onglet compare votre modèle au ",
        strong("modèle de l'auteur"), ", estimé sur les données de l'étude. C'est une hypothèse publiée, pas la réalité.") })
  observeEvent(input$scen, if (pub()) updateSliderInput(session, "rep_n", value = max(50, round(sc()$publie$N / 50) * 50)))
  observeEvent(list(input$scen, input$origine), updateCheckboxInput(session, "montrer_vrai", value = FALSE,
    label = if (pub()) "Montrer le modèle de l'auteur" else "Montrer le modèle qui a généré les données"))
  output$titre_vrai <- renderText(VM("Votre modèle comparé au vrai modèle"))
  output$leg_vrai <- renderUI(VMh(p(class = "small", span(style = "color:#1b9e77;font-weight:600", "Vert : flèche présente dans les deux. "),
               span(style = "color:#d95f02;font-weight:600", "Orange tireté : flèche superflue (absente du vrai modèle). "),
               span(style = "color:#c0392b;font-weight:600", "Rouge pointillé : flèche manquante."))))
  output$rep_intro <- renderUI({
    if (import_mode()) return(div(class = "alert alert-info", "Les réplications pédagogiques nécessitent un modèle générateur connu. Pour des données importées, définissez séparément un scénario de planification; aucune vérité n'est déduite de votre fichier."))
    tagList(
    if (pub()) div(class = "alert alert-info small", strong("Étude publiée : "), "les réplications supposent que le modèle de l'auteur est juste et tirent de nouveaux échantillons de ce modèle."),
    VMh(p("Une étude n'est qu'un échantillon. Ici, on refait la même étude des centaines de fois :
           chaque réplication tire un nouvel échantillon du ", strong("vrai modèle"), " et y ajuste
           ", strong("votre modèle"), " (celui de Construire et évaluer) et le vrai modèle.")))
  })
  donnees <- reactive({ x <- donnees_appliquees(); req(x); x$data })
  edges <- reactiveVal(SCENARIOS[[1]]$depart)
  # Coordonnées graphiques : aucun effet sur les paramètres du modèle.
  positions_variables <- reactiveVal(NULL)
  vars_diagramme <- reactive({
    v <- sc()$vars
    p <- positions_variables()
    if (!is.null(p) && all(v$nom %in% p$nom)) {
      k <- match(v$nom,p$nom)
      if (all(is.finite(p$x[k])) && all(is.finite(p$y[k]))) {
        v$x <- p$x[k]; v$y <- p$y[k]
      }
    }
    v
  })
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
  cle_donnees <- reactive(empreinte_donnees_simpath(donnees_eff()))
  signature_analyse <- reactive(signature_modele_workflow(cle_donnees(), edges_eff(), covs_eff(), actives(), options_estimation()))
  signature_eff <- reactive(signature_workflow(list(analysis = signature_analyse(), B = input$nboot, seed = input$graine_boot)))
  signature_rep <- reactive(signature_workflow(list(scenario = if (import_mode()) "import" else input$scen,
    population = if (import_mode()) NULL else sc(), edges = canonique_liens(edges_eff(), c("de", "vers")),
    covs = sort(cle_cov(covs_eff())), variables = actives(), n = input$rep_n, R = input$rep_R,
    seed = input$graine_rep, options = options_estimation())))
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
    p <- pile(); p[[length(p) + 1]] <- list(e = e, c = covs(), avance = isTRUE(input$avance) || nrow(covs()) > 0); if (length(p) > 30) p <- p[-1]; pile(p)
    etiquette(label); edges(nouv); covs(nc)
  }

  observeEvent(list(input$scen, input$origine, import_cache()), {
    if (import_mode()) {
      x <- import_cache(); req(x)
      appliquer_jeu(x$data, x$metadata)
      a <- x$restore; g <- x$garder
      edges(if (!is.null(a$model$edges)) a$model$edges else if (!is.null(g)) g$edges else sc()$depart)
      covs(if (!is.null(a$model$covs)) a$model$covs else if (!is.null(g)) g$covs else COV_VIDE)
      if (!is.null(a$options$estimator)) updateSelectInput(session, "estimateur", selected = a$options$estimator)
      if (!is.null(a$options$missing)) updateSelectInput(session, "manquants", selected = a$options$missing)
      if (!is.null(a$decisions) && is.data.frame(a$decisions)) decisions(a$decisions)
      else if (!is.null(g$decisions)) decisions(g$decisions)
      else decisions(decisions()[0, , drop = FALSE])
      if (!is.null(x$note)) decisions(rbind(decisions(), data.frame(date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
        decision = x$note, data_id = x$metadata$data_id, model_id = "", stringsAsFactors = FALSE)))
      if (!is.null(a$model$variables)) session$onFlushed(function() updateCheckboxGroupInput(session, "mesurees", selected = a$model$variables), once = TRUE)
      updateCheckboxInput(session, "avance", value = nrow(covs()) > 0)
    } else {
      appliquer_simulation(); edges(sc()$depart); covs(COV_VIDE)
      decisions(decisions()[0, , drop = FALSE])
    }
    # Un nouveau scénario / jeu de données retrouve sa propre disposition.
    positions_variables(sc()$vars[, c("nom", "x", "y"), drop = FALSE])
    memo(list()); pile(list()); journal(NULL); derniere_cle(""); etiquette("Modèle initial")
    session$sendCustomMessage("simpath_reinitialiser_selection", list())
    updateCheckboxInput(session, "montrer_vrai", value = FALSE)
  })
  # Le glisser-déposer ne change jamais les flèches, le journal ou l'estimation.
  observeEvent(input$deplacer_variable, {
    g <- input$deplacer_variable
    v <- sc()$vars$nom
    if (!is.list(g) || !is.character(g$variable) || length(g$variable) != 1L ||
        !g$variable %in% v || !g$variable %in% actives()) return()
    x <- suppressWarnings(as.numeric(g$x)); y <- suppressWarnings(as.numeric(g$y))
    if (length(x) != 1L || length(y) != 1L ||
        !is.finite(x) || !is.finite(y)) return()
    # Même zone dessinable que celle prévue côté navigateur.
    ancien <- vars_diagramme()
    hauteur <- as.integer(ceiling(max(460, max(ancien$y, 0) + 90)))
    if (x < 38 || x > 902 || y < 40 || y > hauteur - 90) return()
    j <- match(g$variable, ancien$nom)
    ancien$x[j] <- round(x); ancien$y[j] <- round(y)
    positions_variables(ancien[, c("nom", "x", "y"), drop = FALSE])
  })
  observeEvent(input$positions_depart, {
    positions_variables(sc()$vars[, c("nom", "x", "y"), drop = FALSE])
    session$sendCustomMessage("simpath_reinitialiser_selection", list())
  })
  observeEvent(input$m_depart, set_edges(sc()$depart, "Modèle de départ", COV_VIDE))
  observeEvent(input$m_vide, set_edges(vide, "Toutes les flèches effacées", COV_VIDE))
  observeEvent(input$m_sature, {
    v <- actives()
    g <- expand.grid(i = seq_along(v), j = seq_along(v)); g <- g[g$i < g$j, ]
    set_edges(data.frame(de = v[g$i], vers = v[g$j], stringsAsFactors = FALSE), "Modèle saturé", COV_VIDE)
  })
  observeEvent(input$annuler, {
    p <- pile()
    if (!length(p)) { showNotification("Rien à annuler.", duration = 3); return() }
    ancien <- p[[length(p)]]
    etiquette("Annulation des flèches et covariances"); edges(ancien$e); covs(ancien$c); pile(p[-length(p)])
    updateCheckboxInput(session, "avance", value = isTRUE(ancien$avance) || nrow(ancien$c) > 0)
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
    valides <- actives()
    if (length(de) != 1L || length(vers) != 1L ||
        !de %in% valides || !vers %in% valides) {
      showNotification("Sélection de variable périmée ou non mesurée. Recommencez sur le diagramme actuel.",
                       type = "warning", duration = 6)
      return()
    }
    if (identical(de, vers)) {
      showNotification("Choisissez deux variables distinctes pour tracer une flèche.",
                       type = "warning", duration = 5)
      return()
    }
    e <- edges()
    if (any(e$de == de & e$vers == vers)) { set_edges(e[!(e$de == de & e$vers == vers), ], paste("−", fl(de, vers))); return() }
    inverse <- e$de == vers & e$vers == de
    e2 <- e[!inverse, ]
    if (cree_boucle(e2, de, vers)) {
      showNotification(sprintf("La flèche %s → %s créerait une boucle : le modèle doit rester sans cycle dirigé.", de, vers),
                       type = "warning", duration = 6); return()
    }
    if (any(inverse)) showNotification(sprintf("Flèche inversée : %s → %s.", de, vers), duration = 4)
    set_edges(rbind(e2, data.frame(de = de, vers = vers, stringsAsFactors = FALSE)),
              paste(if (any(inverse)) "⇄" else "+", fl(de, vers)))
  }
  # Clics sur les boîtes et sur les flèches : même entrée Shiny.
  # Une suppression explicite ne peut jamais réajouter une flèche.
  retirer_fleche <- function(de, vers) {
    v <- sc()$vars$nom
    if (length(de) != 1L || length(vers) != 1L ||
        !is.character(de) || !is.character(vers) ||
        !de %in% v || !vers %in% v) return(invisible(FALSE))
    e <- edges()
    a_retirer <- e$de == de & e$vers == vers
    if (!any(a_retirer)) return(invisible(FALSE))
    set_edges(e[!a_retirer, , drop = FALSE], paste("−", fl(de, vers)))
    invisible(TRUE)
  }
  observeEvent(input$fleche_clic, {
    msg <- input$fleche_clic
    if (isTRUE(getOption("simPath.traceClics", FALSE)))
      message(sprintf("[simPath] Geste reçu : %s | %s → %s | présente : %s",
        if (identical(msg$action, "supprimer")) "suppression" else "création/inversion",
        as.character(msg$de), as.character(msg$vers),
        any(edges()$de == msg$de & edges()$vers == msg$vers)))
    if (identical(msg$action, "supprimer")) retirer_fleche(msg$de, msg$vers)
    else basculer(msg$de, msg$vers)
  })
  # Compatibilité avec un ancien navigateur encore ouvert pendant la mise à jour.
  observeEvent(input$fleche_suppr, retirer_fleche(input$fleche_suppr$de, input$fleche_suppr$vers))
  output$ui_ajout <- renderUI({
    v <- setNames(actives(), lib(actives()))
    tagList(selectInput("aj_de", "De (cause)", v), selectInput("aj_vers", "Vers (effet)", v, v[2]),
            actionButton("aj_go", "Ajouter / retirer", class = "btn-sm btn-outline-primary w-100"))
  })
  observeEvent(input$aj_go, basculer(input$aj_de, input$aj_vers))

  # Avec un CSV importé, le modèle est initialement sans flèche. Un formulaire
  # visible permet de spécifier un effet sans devoir trouver un menu replié.
  # Les coefficients restent estimés par lavaan, jamais supposés connus.
  output$ui_import_fleche <- renderUI({
    if (!import_mode() || is.null(import_cache())) return(NULL)
    v <- actives()
    if (length(v) < 2L) return(NULL)
    choix <- setNames(v, lib(v))
    div(class = "mt-2 p-2 border rounded", style = "background:#f5f9fd;",
      strong("Ajouter un effet hypothétique"),
      p(class = "small text-muted mb-2",
        "Choisissez la cause supposée et la variable à expliquer. Une flèche est une hypothèse, pas une preuve de causalité."),
      selectInput("import_de", "De (cause)", choix, selected = v[1]),
      selectInput("import_vers", "Vers (effet)", choix, selected = v[2]),
      actionButton("import_aj_go", "Ajouter la flèche →", class = "btn-primary w-100"),
      p(class = "small text-muted mb-0 mt-2",
        "Pour calculer un effet indirect, construisez une chaîne, par exemple A → M → Y."))
  })
  observeEvent(input$import_aj_go, {
    if (!import_mode() || is.null(import_cache())) return()
    de <- input$import_de; vers <- input$import_vers
    autorisees <- actives()
    if (length(de) != 1L || length(vers) != 1L ||
        !de %in% autorisees || !vers %in% autorisees || identical(de, vers)) {
      showNotification("Choisissez deux variables distinctes et actuellement mesurées.",
                       type = "warning", duration = 6)
      return()
    }
    e <- edges()
    if (any(e$de == de & e$vers == vers)) {
      showNotification("Cette flèche est déjà présente. Cliquez dessus dans le diagramme pour la retirer.",
                       type = "message", duration = 5)
      return()
    }
    basculer(de, vers)
    if (any(edges()$de == de & edges()$vers == vers)) {
      showNotification(sprintf("Flèche ajoutée : %s. Les coefficients seront estimés à partir du CSV.", fl(de, vers)),
                       type = "message", duration = 5)
    }
  })

  res <- reactive({
    validate(need(nrow(edges_eff()) > 0, "Ajoutez au moins une flèche : cliquez une variable, puis une autre."))
    opt <- options_estimation()
    ajuster_chemins(donnees_eff(), edges_eff(), actives(), covs = covs_eff(), mi_cov = isTRUE(input$avance),
                   estimator = opt$estimator, missing = opt$missing)
  })
  res2 <- reactive({ req(nrow(edges_eff()) > 0); res() })   # sorties secondaires : silencieuses si modèle vide
  coefs <- reactive({ r <- res2(); req(r$ok); coefs_fleches(r) })
  res_ou_null <- reactive(tryCatch({ r <- res(); if (isTRUE(r$ok)) r else NULL }, error = function(e) NULL))

  # ── Historique : une ligne par modèle estimé ──
  derniere_cle <- reactiveVal("")
  observeEvent(list(edges_eff(), covs_eff(), donnees_eff(), options_estimation()), {
    e <- edges_eff(); cle <- signature_analyse()
    if (cle == derniere_cle()) return()
    derniere_cle(cle)
    r <- res_ou_null(); j <- journal()
    ligne <- data.frame(date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), quoi = etiquette(), cle = cle_donnees(),
                        model_id = cle, n = if (is.null(r)) NA_integer_ else r$n,
                        n_input = nrow(donnees_eff()), estimator = options_estimation()$estimator,
                        missing = options_estimation()$missing, chisq = if (is.null(r)) NA else r$fm[["chisq"]],
                        df = if (is.null(r)) NA else r$fm[["df"]], cfi = if (is.null(r)) NA else r$fm[["cfi"]],
                        stringsAsFactors = FALSE)
    journal(rbind(j, ligne)); etiquette("Données ou variables mesurées modifiées")
  })
  output$historique <- renderUI({
    j <- journal(); req(j)
    j$dchi <- c(NA, diff(j$chisq)); j$dchi[c(FALSE, j$cle[-1] != j$cle[-nrow(j)] | j$estimator[-1] != j$estimator[-nrow(j)] | j$missing[-1] != j$missing[-nrow(j)])] <- NA   # Δχ² seulement sur les mêmes données
    j <- tail(j, 8); j <- j[nrow(j):1, ]
    lignes <- lapply(seq_len(nrow(j)), function(i) tags$tr(class = if (i == 1) "dernier" else NULL,
      tags$td(j$quoi[i]),
      tags$td(if (is.na(j$chisq[i])) "—" else sprintf("%s (%d)", fr(j$chisq[i], 1), as.integer(j$df[i]))),
      tags$td(if (is.na(j$dchi[i])) "" else sprintf("%s%s", if (j$dchi[i] > 0) "+" else "", fr(j$dchi[i], 1))),
      tags$td(if (is.na(j$cfi[i])) "—" else fr(j$cfi[i], 3))))
    tagList(tags$table(class = "table histo",
      tags$thead(tags$tr(tags$th("Modification"), tags$th("χ² (ddl)"), tags$th("Δχ²"), tags$th("CFI"))),
      tags$tbody(lignes)),
      p(class = "small text-muted", "La ligne en gras est le modèle actuel. Δχ² est ici une différence descriptive entre deux lignes, pas un test statistique. Elle est absente quand les données, les variables ou les options ont changé. Les tests de modèles emboîtés, notamment avec MLR, se trouvent dans Comparer. ",
        "Le bouton « Annuler la dernière modification » revient en arrière."))
  })

  # ── Missions ──
  reussies <- reactiveVal(list())
  ctx_mission <- reactive({
    r <- res_ou_null()
    list(e = edges_eff(), fm = if (is.null(r)) NULL else r$fm, masques = masques(), memo = memo(),
         isoles = if (is.null(r)) character(0) else r$isoles, vrai = sc()$vrai[, c("de", "vers")],
         covs = covs_eff(), vrai_cov = vrai_cov(sc()), bow = paires_arc(edges_eff(), covs_eff()),
         non_ident = isTRUE(tryCatch(res()$non_ident, error = function(e) FALSE)),
         effects_current = { ef <- tryCatch(eff(), error = function(e) NULL)
           resultat_courant_workflow(ef, signature_eff()) && isTRUE(attr(ef, "diagnostics")$valid) })
  })
  observe({
    req(!import_mode())
    ms <- MISSIONS[[input$scen]]; ctx <- ctx_mission()
    ok <- vapply(ms, function(m) isTRUE(tryCatch(m$test(ctx), error = function(e) FALSE)), logical(1))
    exige_effets <- vapply(ms, function(m) grepl("calculez|calculer les effets", m$texte, ignore.case = TRUE), logical(1))
    ok[exige_effets] <- ok[exige_effets] & isTRUE(ctx$effects_current)
    rr <- isolate(reussies()); avant <- rr[[input$scen]]; if (is.null(avant)) avant <- rep(FALSE, length(ms))
    neuf <- ok & !avant
    if (any(neuf)) {
      showNotification(sprintf("Mission %s réussie !", paste(which(neuf), collapse = ", ")), type = "message", duration = 5)
      rr[[input$scen]] <- avant | ok; reussies(rr)
    }
  })
  output$titre_missions <- renderUI({
    if (import_mode()) return(span("Démarche de recherche"))
    n <- sum(reussies()[[input$scen]]); tot <- length(MISSIONS[[input$scen]])
    span("Missions ", span(class = "badge bg-secondary", sprintf("%d / %d", n, tot)))
  })
  output$missions <- renderUI({
    if (import_mode()) return(div(class = "alert alert-info", "Pour vos données, consignez votre question, vos choix et leurs justifications dans le Journal des décisions. Les missions automatiques concernent les scénarios pédagogiques."))
    ms <- MISSIONS[[input$scen]]; ok <- reussies()[[input$scen]]; if (is.null(ok)) ok <- rep(FALSE, length(ms))
    tagList(lapply(seq_along(ms), function(i) div(class = paste("mission", if (ok[i]) "ok"),
      div(class = "puce", if (ok[i]) icon("check") else i),
      div(ms[[i]]$texte, if (ok[i]) div(class = "retenir", strong("À retenir : "), ms[[i]]$retenir)))),
      p(class = "small text-muted mt-2", "Une mission réussie conserve la trace du travail réalisé. Elle ne valide pas automatiquement un modèle ou des données modifiés ensuite."))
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
  coefs_aff <- function(cf, std = TRUE) data.frame(de = cf$de, vers = cf$vers, val = if (std) cf$beta else cf$b, p = cf$p,
                                                    d = if (std) 2L else dec_se(cf$se))
  output$diagramme <- renderUI({
    e <- edges_eff(); co <- NULL; r2 <- NULL
    r <- res_ou_null()
    if (!is.null(r)) {
      co <- coefs_aff(coefs(), input$aff == "std")
      if (input$aff_r2) r2 <- r$r2
    }
    svg_diagramme(vars_diagramme(), e, co, r2, masques = masques(), rexo = cor_modele_workflow(r),
                  erreurs = erreurs_aff(r), covs = covs_aff(r), clic_err = isTRUE(input$avance))
  })

  output$ajustement <- renderUI({
    r <- res()
    if (!r$ok) return(div(class = "alert alert-danger", r$msg,
      if (isTRUE(r$echelles$probleme) && import_mode()) p(class = "mb-0 mt-2", strong("Remède : "),
        "cliquez sur « Changer ces unités » dans le panneau de gauche, sous « Importer les données ».")))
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
      if (length(r$arcs_bow)) div(class = "alert alert-info small", "Ce modèle contient une flèche et une covariance résiduelle entre une même paire. Cette configuration demande une vérification d'identification; elle n'est pas à elle seule une preuve de non-identification."),
      if (length(r$warnings)) div(class = "alert alert-warning small", paste(unique(r$warnings), collapse = " ")) ,
      div(class = paste0("verdict-", lec$niveau), lec$texte),
      p(class = "small text-muted mt-2", sprintf(
        "Les degrés de liberté expriment les contraintes du modèle complet. N analysé = %d. Estimateur : %s ; manquants : %s. Les seuils affichés sont des repères, à interpréter avec les résidus, la précision et la question scientifique.", r$n, options_estimation()$estimator, options_estimation()$missing)),
      if (length(r$isoles)) div(class = "alert alert-warning mt-2", sprintf(
        "Sans flèche : %s. Le modèle suppose donc que cette variable n'est corrélée à aucune autre.",
        paste(lib(r$isoles), collapse = ", ")))
    )
  })

  output$coefs <- renderTable({
    cf <- coefs(); r2 <- res()$r2
    fr <- function(x, d = 2) ifelse(is.na(x), "—", get("fr", envir = globalenv())(x, d))
    fp <- function(x) ifelse(is.na(x), "—", get("fp", envir = globalenv())(x))
    d <- dec_se(cf$se)   # décimales selon l'erreur-type : 0,013 (0,003) plutôt que 0,01 (0,00)
    out <- data.frame(Chemin = paste(lib(cf$de), "→", lib(cf$vers)), b = frd(cf$b, d), `IC 95 % de b` = sprintf("[%s ; %s]", frd(cf$ci_lower, d), frd(cf$ci_upper, d)),
               `E.-T.` = frd(cf$se, d), z = fr(cf$z), p = fp(cf$p), `β` = fr(cf$beta), check.names = FALSE)
    pe <- res()$pe; pe <- pe[pe$op == "~~" & pe$lhs != pe$rhs & pe$lhs %in% unique(cf$vers) & pe$rhs %in% unique(cf$vers), ]
    if (nrow(pe)) out <- rbind(out, data.frame(Chemin = paste("Erreurs", lib(pe$lhs), "↔", lib(pe$rhs)),
      b = frd(pe$est, dec_se(pe$se)), `IC 95 % de b` = sprintf("[%s ; %s]", frd(pe$ci.lower, dec_se(pe$se)), frd(pe$ci.upper, dec_se(pe$se))), `E.-T.` = frd(pe$se, dec_se(pe$se)), z = fr(pe$z), p = fp(pe$pvalue), `β` = paste("r =", fr(pe$std.all)), check.names = FALSE))
    out
  }, align = "lrrrrrr", sanitize.text.function = identity, width = "100%")
  output$lect_coefs <- renderUI({
    cf <- coefs(); r2 <- res()$r2
    i <- which.max(abs(cf$beta)); ns <- cf[!is.na(cf$p) & cf$p >= .05, ]
    tagList(
      p(sprintf("Le coefficient standardisé le plus grand en valeur absolue est %s → %s (β = %s). Dans l'équation du modèle, une unité d'écart-type du prédicteur reçoit ce poids dans l'explication de la variable d'arrivée, elle-même standardisée.",
                lib(cf$de[i]), lib(cf$vers[i]), fr(cf$beta[i]))),
      if (nrow(ns)) p(sprintf("Non significatif au seuil de 0,05 : %s. Une flèche non significative ne démontre pas l'absence d'effet. Examinez l'intervalle de confiance et la précision nécessaire à votre question.",
                              paste(paste(lib(ns$de), "→", lib(ns$vers)), collapse = " ; "))),
      p(sprintf("Part de variance expliquée : %s. Le reste (1 − R²) est la variance standardisée du terme d'erreur, inscrite dans son cercle : la variance non expliquée par les prédicteurs du modèle.",
                paste(sprintf("%s %s", lib(names(r2)), fr(r2)), collapse = " ; "))),
      if (nrow(covs_eff())) p("Une corrélation entre deux erreurs (arc violet) représente une association résiduelle. Une cause commune omise est une explication possible; le paramètre ne permet pas d'identifier cette cause. Dans les lignes Erreurs du tableau, b désigne la covariance dans les unités originales et r la corrélation résiduelle."),
      p(class = "small text-muted", "b est le coefficient de l'équation structurelle dans les unités originales : unités de la variable expliquée par unité du prédicteur. Avec certaines covariances résiduelles, il ne correspond pas à une simple pente de régression conditionnelle observée. β est la solution entièrement standardisée. Classer des β ne constitue pas un test de leur différence.")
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
        txt <- fr(x, 2); st <- sprintf("background:%s;%s", couleur(x, 4), if (abs(x) > 1.96) "font-weight:700;" else "")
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
        "Un résidu nul (0,00 ou z = 0,00) concerne une paire que le modèle reproduit par construction."))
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
      if (!is.na(zab)) sprintf(", z = %s", fr(zab, 2)) else "",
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
    svg_diagramme(vars_diagramme(), r$edges, coefs_aff(coefs()), interactif = FALSE, masques = masques(),
                  hl = hl, rexo = cor_modele_workflow(r), hauteur = 470,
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
    R <- cor_descriptive_workflow(donnees_eff()); colnames(R) <- rownames(R) <- lib(colnames(R))
    R[upper.tri(R)] <- NA
    out <- as.data.frame(apply(R, 2, function(x) ifelse(is.na(x), "", fr(x))))
    cbind(Variable = rownames(R), out)
  }, align = "l")
  output$desc <- renderTable({
    d <- donnees_eff()
    data.frame(Variable = lib(names(d)), Moyenne = fr(colMeans(d, na.rm = TRUE)), `Écart-type` = fr(sapply(d, sd, na.rm = TRUE)),
               check.names = FALSE)
  }, align = "lrr")

  # ── Effets indirects : résultat lié aux données, au modèle et aux options ──
  eff <- eventReactive(input$go_eff, {
    r <- res(); validate(need(isTRUE(r$ok), "Corrigez les difficultés d'estimation avant de calculer les effets."))
    cv <- covs_eff(); opt <- options_estimation()
    B <- if (nrow(cv)) min(input$nboot, 500) else input$nboot
    validate(need(is.finite(input$graine_boot) && input$graine_boot >= 1, "Saisissez une graine de bootstrap valide."))
    sig <- signature_eff(); provenance <- donnees_appliquees()$meta
    provenance$original_data_id <- provenance$data_id; provenance$data_id <- cle_donnees()
    provenance$variables <- actives(); provenance$n_analyzed <- r$n
    e <- withProgress(message = sprintf("Bootstrap en cours (%d échantillons demandés)…", B),
      decomposer_effets(donnees_eff(), edges_eff(), B_boot = B, graine = as.integer(input$graine_boot), covs = cv,
                       estimator = opt$estimator, missing = opt$missing))
    if (!is.null(e)) {
      attributs <- attributes(e)[setdiff(names(attributes(e)), c("names", "row.names", "class"))]
      e <- e[order(-abs(e$total)), , drop = FALSE]
      for (nom_attribut in names(attributs)) attr(e, nom_attribut) <- attributs[[nom_attribut]]
      attr(e, "edges") <- edges_eff(); attr(e, "covs") <- cv; attr(e, "B") <- B
      attr(e, "workflow_signature") <- sig; attr(e, "analysis_signature") <- signature_analyse()
      attr(e, "provenance") <- provenance; attr(e, "options") <- opt
      attr(e, "seed") <- as.integer(input$graine_boot)
      attr(e, "computed_at") <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
    }
    e
  })
  eff_etat <- reactive(tryCatch(list(result = eff(), erreur = ""),
    error = function(e) list(result = NULL, erreur = conditionMessage(e))))
  eff_observe <- reactive(eff_etat()$result)
  eff_valide <- reactive({
    e <- eff_observe()
    validate(need(!is.null(e), "Cliquez Calculer les effets pour cette analyse."))
    validate(need(resultat_courant_workflow(e, signature_eff()), "Les données, le modèle ou les options ont changé. Recalculez les effets."))
    validate(need(isTRUE(attr(e, "diagnostics")$valid), "Le bootstrap n'a pas fourni assez de réplications valides. Les intervalles ne sont pas interprétables; consultez les diagnostics."))
    e
  })
  # Effets affichés : bootstrap à jour s'il existe, sinon effets ponctuels du modèle courant
  eff_boot_courant <- reactive({
    e <- eff_observe()
    if (!is.null(e) && resultat_courant_workflow(e, signature_eff()) && isTRUE(attr(e, "diagnostics")$valid)) e else NULL
  })
  eff_aff <- reactive({
    e <- eff_boot_courant(); boot <- !is.null(e)
    if (!boot) {
      r <- res(); validate(need(isTRUE(r$ok), "Le modèle courant doit avoir une estimation valide."))
      e <- effets_ponctuels(r)
      validate(need(!is.null(e), "Aucune paire de variables n'est reliée par un chemin causal dans ce modèle."))
      attr(e, "edges") <- r$edges; attr(e, "covs") <- covs_eff()
    }
    e <- ordonner_effets(e, attr(e, "edges")); attr(e, "boot") <- boot
    e
  })
  output$etat_eff <- renderUI({
    if (import_mode() && nrow(edges_eff()) == 0L) {
      return(div(class = "alert alert-info",
        "Les données CSV sont importées, mais aucun chemin n'est encore défini. ",
        "Dans « Construire et évaluer », choisissez deux variables sous « Ajouter un effet hypothétique » et ajoutez une flèche. ",
        "Pour étudier un effet indirect, reliez au moins trois variables par une chaîne A → M → Y."))
    }
    e <- eff_observe()
    if (is.null(e)) {
      msg <- eff_etat()$erreur
      return(if (nzchar(msg)) div(class = "alert alert-warning", paste("Calcul des intervalles interrompu :", msg))
        else div(class = "alert alert-light border", "Effets calculés à partir du modèle courant. Pour savoir s'ils se distinguent de zéro, ",
                 "ajoutez leurs intervalles de confiance : bouton ", strong("Calculer les intervalles (bootstrap)"), " à gauche."))
    }
    meta <- attr(e, "provenance"); dg <- attr(e, "diagnostics")
    courant <- resultat_courant_workflow(e, signature_eff())
    valide <- isTRUE(dg$valid)
    tagList(
      div(class = if (courant && valide) "alert alert-info" else "alert alert-warning",
        if (!courant) "Intervalles calculés pour un état précédent (données, modèle ou options) : les effets affichés sont ceux du modèle courant, sans intervalles. Relancez le bootstrap. "
          else if (!valide) "Calcul lié à l'analyse courante, mais trop de réplications sont invalides. Intervalles exclus du rapport. "
          else "Résultat à jour. ",
        sprintf("N du fichier = %d, N analysé = %d ; données sélectionnées %s ; graine du bootstrap %d ; calcul du %s.",
          meta$n, meta$n_analyzed, substr(meta$data_id, 1, 10), attr(e, "seed"), attr(e, "computed_at"))),
      if (!is.null(dg)) p(class = "small", sprintf("Bootstrap : %s tirages demandés, %s résultats valides, %s échecs.",
        dg$attempted, dg$successful, dg$failed)),
      if (!is.null(dg$warning) && nzchar(dg$warning)) p(class = "small text-muted", dg$warning),
      if (length(dg$failure_reasons)) p(class = "small text-muted", paste(names(dg$failure_reasons), unlist(dg$failure_reasons), sep = " : ", collapse = " ; ")))
  })
  output$tab_eff <- renderDT({
    e <- eff_aff(); boot <- isTRUE(attr(e, "boot"))
    ic <- function(lo, hi, ok = TRUE) ifelse(!ok, "—", ifelse(is.finite(lo) & is.finite(hi), sprintf("[%s ; %s]", fr(lo, 3), fr(hi, 3)), "—"))
    t <- data.frame(Cause = lib(e$cause), Effet = lib(e$effet), Direct = fr(e$direct, 3),
                    Indirect = ifelse(e$a_indirect, fr(e$indirect, 3), "—"), check.names = FALSE)
    if (boot) t$`IC 95 % indirect` <- ic(e$ind_lo, e$ind_hi, e$a_indirect)
    t$Total <- fr(e$total, 3)
    if (boot) t$`IC 95 % total` <- ic(e$tot_lo, e$tot_hi)
    datatable(t, rownames = FALSE, selection = list(mode = "single", selected = 1),
              options = list(dom = "t", pageLength = 50, ordering = FALSE))
  })
  ligne_eff <- reactive({ e <- eff_aff(); i <- input$tab_eff_rows_selected; if (!length(i) || i[1] > nrow(e)) i <- 1L; e[i[1], , drop = FALSE] })
  output$titre_eff_diag <- renderText({ x <- ligne_eff(); sprintf("Les chemins de %s vers %s", lib(x$cause), lib(x$effet)) })
  output$eff_diag <- renderUI({
    x <- ligne_eff(); resultat <- eff_aff(); e <- attr(resultat, "edges"); cv <- attr(resultat, "covs")
    tagList(svg_diagramme(vars_diagramme(), e, coefs_aff(coefs()), interactif = FALSE, masques = masques(),
                          hl = chemins_paire(e, x$cause, x$effet, non_causal = FALSE), hauteur = 470,
                          covs = if (nrow(cv)) cv else NULL),
      p(class = "mt-2", sprintf("Effet total %s = direct %s + indirect %s. Chaque chemin indirect vaut le produit des coefficients standardisés le long de ses flèches; plusieurs contributions peuvent se compenser.",
                                fr(x$total, 3), fr(x$direct, 3), fr(x$indirect, 3))))
  })
  output$lect_eff <- renderUI({
    e <- eff_aff(); boot <- isTRUE(attr(e, "boot"))
    ind <- e[e$a_indirect, , drop = FALSE]
    if (!nrow(ind)) return(p("Le graphe ne contient aucun chemin indirect. Un effet absent du graphe est fixé à zéro par la spécification."))
    if (!boot) return(tagList(tags$ul(lapply(seq_len(nrow(ind)), function(i) { x <- ind[i, ]
        tags$li(sprintf("%s → %s : indirect %s (total %s).", lib(x$cause), lib(x$effet), fr(x$indirect, 3), fr(x$total, 3))) })),
      p("Ces valeurs décrivent le modèle estimé. Pour juger si un effet indirect se distingue de zéro, calculez ses intervalles de confiance par bootstrap."),
      p(class = "small text-muted", "Un effet indirect statistique ne démontre pas à lui seul un mécanisme causal. L'ordre temporel, le plan d'étude et les causes communes possibles doivent être discutés.")))
    lignes <- lapply(seq_len(nrow(ind)), function(i) {
      x <- ind[i, ]; fini <- all(is.finite(c(x$ind_lo, x$ind_hi)))
      sig <- fini && (x$ind_lo > 0 || x$ind_hi < 0)
      interpretation <- if (!fini) "intervalle indisponible : consultez les diagnostics de calcul"
        else if (sig) "l'intervalle exclut zéro sous ce modèle"
        else "l'intervalle contient zéro; il ne démontre pas l'absence d'un effet indirect"
      tags$li(sprintf("%s → %s : indirect %s, IC 95 %% [%s ; %s] — %s.", lib(x$cause), lib(x$effet),
                      fr(x$indirect, 3), fr(x$ind_lo, 3), fr(x$ind_hi, 3), interpretation))
    })
    tagList(tags$ul(lignes),
      p(class = "small text-muted", "Une flèche directe absente fixe le direct à zéro; un direct estimé imprécis ne prouve pas qu'il est nul. Un effet indirect statistique ne démontre pas à lui seul un mécanisme causal. L'ordre temporel, le plan d'étude et les causes communes possibles doivent être discutés."))
  })

  # ── Comparer : spécifications et résultats complets ──
  observeEvent(input$memo, {
    r <- tryCatch(res(), error = function(e) NULL)
    if (is.null(r) || !isTRUE(r$ok)) { showNotification("Le modèle actuel n'a pas une estimation valide à mémoriser.", type = "error"); return() }
    m <- memo(); nom <- trimws(input$nom_mod); if (!nzchar(nom)) nom <- paste("Modèle", length(m) + 1)
    if (!nom %in% names(m) && length(m) >= 5L) showNotification(sprintf("Capacité de cinq modèles : %s est retiré de la liste.", names(m)[1]), type = "warning")
    meta <- donnees_appliquees()$meta
    meta$original_data_id <- meta$data_id; meta$data_id <- cle_donnees(); meta$variables <- actives()
    meta$n_analyzed <- r$n
    item <- list(edges = edges_eff(), covs = r$covs, vars = actives(), fm = r$fm, res = r,
                 graine = meta$seed, n = r$n, donnees = cle_donnees(), masques = masques(),
                 options = options_estimation(), data_meta = meta, model_id = signature_analyse())
    memo(memoriser_workflow(m, nom, item))
    updateTextInput(session, "nom_mod", value = paste("Modèle", LETTERS[min(26, length(memo()) + 1)]))
  })
  observeEvent(input$vider_memo, memo(list()))
  memoires_comparables <- reactive({
    m <- memo()
    length(m) <= 1L || length(unique(vapply(m, function(x) signature_workflow(list(data = x$donnees, options = x$options)), character(1)))) == 1L
  })
  output$tab_memo <- renderTable({
    m <- memo(); validate(need(length(m) > 0, "Mémorisez le modèle affiché dans Construire et évaluer pour commencer."))
    do.call(rbind, lapply(names(m), function(k) { x <- m[[k]]; f <- x$fm
      data.frame(`Modèle` = k, N = x$n, Données = substr(x$donnees, 1, 10), Estimateur = x$options$estimator,
        `χ²` = fr(f[["chisq"]]), ddl = as.integer(f[["df"]]), CFI = fr(f[["cfi"]], 3), RMSEA = fr(f[["rmsea"]], 3),
        SRMR = fr(f[["srmr"]], 3), AIC = fr(f[["aic"]], 1), BIC = fr(f[["bic"]], 1), check.names = FALSE) }))
  }, align = "lrrlrrrrrrr")
  output$lect_memo <- renderUI({
    m <- memo(); req(length(m) >= 2)
    if (!memoires_comparables()) return(div(class = "alert alert-warning", "Ces mémoires diffèrent par leurs données, leurs variables ou leurs options. Elles sont conservées pour la traçabilité, sans classement global par AIC/BIC. La comparaison sélectionnée ci-dessous vérifie sa validité."))
    aic <- sapply(m, function(x) x$fm[["aic"]]); bic <- sapply(m, function(x) x$fm[["bic"]])
    p(sprintf("Parmi ces analyses comparables : plus petit AIC, %s ; plus petit BIC, %s. Ce classement ne démontre ni un bon ajustement absolu ni la causalité.",
              names(m)[which.min(aic)], names(m)[which.min(bic)]))
  })
  output$ui_cmp <- renderUI({
    m <- memo(); if (length(m) < 2) return(p(class = "text-muted", "Mémorisez au moins deux modèles."))
    tagList(selectInput("cmp1", "Modèle 1", names(m), names(m)[1]), selectInput("cmp2", "Modèle 2", names(m), names(m)[2]))
  })
  comparaison_courante <- reactive({
    m <- memo(); req(length(m) >= 2, input$cmp1 %in% names(m), input$cmp2 %in% names(m), input$cmp1 != input$cmp2)
    compare_modeles(m[[input$cmp1]], m[[input$cmp2]])
  })
  output$cmp_res <- renderUI({
    z <- comparaison_courante()
    tagList(div(class = if (z$type %in% c("incomparable", "invalid", "undetermined")) "alert alert-warning" else "alert alert-info", z$message),
      if (length(z$warnings)) p(class = "small text-muted", paste(unique(z$warnings), collapse = " ")),
      if (identical(z$type, "nested") && all(is.finite(c(z$statistic, z$df, z$pvalue)))) tagList(
        p(if (z$pvalue < .05) "Les restrictions testées dégradent l'ajustement au seuil choisi. Leur interprétation dépend de la question et du plan d'analyse."
          else "Le test ne détecte pas de dégradation au seuil choisi. Cela ne démontre pas que les paramètres restreints sont exactement nuls; examinez précision, puissance et intérêt théorique.")),
      if (!is.null(z$method) && nzchar(z$method)) tags$details(class = "small text-muted mb-2",
        tags$summary("Détails de la méthode"), p(class = "mt-1", z$method,
          ". L'emboîtement est établi à partir des contraintes complètes que chaque modèle impose aux corrélations, puis le test est calculé par lavaan (lavTestLRT).")))
  })
  # Flèches propres à chaque modèle : mises en évidence dans les deux diagrammes
  cle_e <- function(e) if (is.null(e) || !nrow(e)) character(0) else paste(e$de, e$vers, sep = ">")
  classes_diff <- function(e, autre) ifelse(cle_e(e) %in% cle_e(autre), "", "distincte")
  output$cmp_legende <- renderUI({
    m <- memo(); req(input$cmp1 %in% names(m), input$cmp2 %in% names(m))
    e1 <- m[[input$cmp1]]$edges; e2 <- m[[input$cmp2]]$edges
    n1 <- sum(!cle_e(e1) %in% cle_e(e2)); n2 <- sum(!cle_e(e2) %in% cle_e(e1))
    p(class = "small mt-2", span(class = "leg-distincte", "━ "),
      if (n1 + n2 == 0) "Les deux modèles ont les mêmes flèches (ils peuvent différer par les erreurs corrélées ou les variables mesurées)."
      else "En violet épais : les flèches présentes dans un seul des deux modèles.")
  })
  diag_cmp <- function(nom, autre) {
    m <- memo(); req(nom %in% names(m)); e <- m[[nom]]$edges
    ea <- if (autre %in% names(m)) m[[autre]]$edges else e
    tagList(h5(class = "mt-3 mb-1", nom), svg_diagramme(vars_diagramme(), e, interactif = FALSE, masques = m[[nom]]$masques,
                                                       covs = m[[nom]]$covs, vrai = classes_diff(e, ea)))
  }
  output$cmp_d1 <- renderUI(diag_cmp(input$cmp1, input$cmp2))
  output$cmp_d2 <- renderUI(diag_cmp(input$cmp2, input$cmp1))

  # ── Répliquer l'étude : référence et provenance explicites ──
  observeEvent(donnees_appliquees(), {
    if (!import_mode()) updateSliderInput(session, "rep_n", value = max(50, min(2000, round(donnees_appliquees()$meta$n / 50) * 50)))
  })
  repl <- eventReactive(input$go_rep, {
    validate(need(!import_mode(), "La simulation de réplications nécessite un modèle générateur spécifié. Elle n'est pas déduite automatiquement des données importées."))
    e <- edges_eff(); r <- res()
    validate(need(isTRUE(r$ok), "Le modèle courant doit avoir une estimation valide avant cette simulation."))
    validate(need(is.finite(input$graine_rep) && input$graine_rep >= 1, "Saisissez une graine de réplication valide."))
    cv <- covs_eff(); opt <- options_estimation(); sig <- signature_rep()
    out <- withProgress(message = "Réplications en cours…",
      repliquer(input$scen, e, actives(), input$rep_n, as.integer(input$rep_R),
                graine = as.integer(input$graine_rep), covs_u = cv, estimator = opt$estimator, inference = TRUE))
    out$masques <- masques(); out$vrai_exact <- !length(masques()) && meme_modele(e, sc()$vrai, cv, vrai_cov(sc()))
    out$scenario_title <- sc()$titre; out$scenario_id <- input$scen; out$seed <- as.integer(input$graine_rep)
    out$options <- utils::modifyList(if (is.null(out$options)) list() else out$options, opt)
    out$computed_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
    attr(out, "workflow_signature") <- sig
    out
  })
  repl_etat <- reactive(tryCatch(list(result = repl(), erreur = ""),
    error = function(e) list(result = NULL, erreur = conditionMessage(e))))
  repl_observe <- reactive(repl_etat()$result)
  repl_valide <- reactive({
    validate(need(!import_mode(), "Les réplications ci-dessus concernent les scénarios avec générateur connu."))
    x <- repl_observe(); validate(need(!is.null(x), "Lancez les réplications pour ce modèle."))
    validate(need(resultat_courant_workflow(x, signature_rep()), "Le modèle, le scénario ou les réglages ont changé. Relancez les réplications."))
    x
  })
  output$etat_rep <- renderUI({
    x <- repl_observe()
    if (is.null(x)) {
      msg <- repl_etat()$erreur
      return(if (nzchar(msg)) div(class = "alert alert-warning", paste("Réplications interrompues :", msg)) else NULL)
    }
    courant <- !import_mode() && resultat_courant_workflow(x, signature_rep())
    div(class = if (courant) "alert alert-info" else "alert alert-warning",
      if (courant) "Simulation à jour. " else "Simulation précédente : relancez pour les réglages courants. ",
      sprintf("%s ; N = %d ; %d réplications demandées ; graine %d ; %s.", x$scenario_title, x$n, x$R, x$seed, x$computed_at))
  })
  output$rep_tab <- renderUI({
    x <- repl_valide(); s <- x$summary; dg <- x$diagnostics
    pct <- function(z) ifelse(is.finite(z), paste0(fr(100 * z, 1), " %"), "—")
    lignes <- lapply(seq_len(nrow(s)), function(i) tags$tr(tags$td(s$model[i]), tags$td(s$attempted[i]),
      tags$td(s$valid[i]), tags$td(s$failed[i]), tags$td(pct(s$rejection[i])), tags$td(pct(s$rejection_mcse[i]))))
    interpretation <- if (x$df_u == 0) "Le modèle candidat est saturé : l'ajustement global ne peut pas départager ses interprétations. Examinez les paramètres et leurs incertitudes."
      else if (isTRUE(x$population_compatible)) "Le modèle candidat reproduit la covariance de population du scénario. Le taux de rejet mesure ici une erreur de première espèce, avec une fluctuation Monte-Carlo. Des graphes différents peuvent être compatibles avec la même population."
      else "Le modèle candidat impose des contraintes incompatibles avec la population de ce scénario. Le taux de rejet mesure la capacité du test global à détecter cette discordance; il ne mesure pas la puissance d'un chemin particulier."
    tagList(tags$table(class = "table table-sm", tags$thead(tags$tr(tags$th("Modèle"), tags$th("Demandées"), tags$th("Valides"), tags$th("Échecs"),
      tags$th("Rejet du test global"), tags$th("Erreur Monte-Carlo"))), tags$tbody(lignes)),
      p(interpretation),
      p(class = "small text-muted", "Les proportions utilisent les réplications valides, dont le nombre est indiqué. L'erreur Monte-Carlo quantifie l'incertitude due au nombre fini de réplications; elle n'est pas l'erreur-type d'un coefficient dans une étude."),
      if (length(x$masques)) p(sprintf("Variables non mesurées dans le modèle candidat : %s. Le modèle générateur est évalué avec toutes ses variables.", paste(lib(x$masques), collapse = ", "))))
  })
  output$rep_plot <- renderPlot({
    x <- repl_valide(); e <- x$edges; nr <- nrow(x$beta)
    d <- data.frame(chemin = factor(rep(paste(lib(e$de), "→", lib(e$vers)), each = nr), levels = paste(lib(e$de), "→", lib(e$vers))), beta = as.vector(x$beta))
    d <- d[is.finite(d$beta), , drop = FALSE]
    validate(need(nrow(d) > 0, "Aucune réplication valide pour tracer les coefficients."))
    ref <- data.frame(chemin = factor(levels(d$chemin), levels = levels(d$chemin)), cible = x$reference_beta,
                      moy = colMeans(x$beta, na.rm = TRUE))
    ggplot(d, aes(beta)) + geom_histogram(bins = 30, fill = COUL[["bleu"]], colour = "white", alpha = .85) +
      geom_vline(data = ref, aes(xintercept = cible), colour = COUL[["rouge"]], linewidth = 1.3) +
      geom_vline(data = ref, aes(xintercept = moy), colour = "#173d61", linetype = "dashed", linewidth = 1) +
      facet_wrap(~chemin, scales = "free", ncol = 2) + labs(x = "Coefficient standardisé estimé (β)", y = "Réplications valides") +
      scale_x_continuous(labels = scales::label_number(decimal.mark = ",", big.mark = "\u00a0")) +
      scale_y_continuous(labels = scales::label_number(decimal.mark = ",", big.mark = "\u00a0")) +
      theme_minimal(base_size = 16) + theme(strip.text = element_text(face = "bold", size = 15))
  }, height = function() { x <- repl_observe(); if (is.null(x)) 300 else 230 * ceiling(nrow(x$edges) / 2) + 60 })
  output$rep_lect <- renderUI({
    x <- repl_valide()
    tagList(p("Trait rouge : coefficient de population du modèle candidat, ajusté à la population du scénario. Tirets : moyenne des estimations."),
      p("Cette référence correspond au même paramètre que l'estimation. Une flèche inversée ou un médiateur omis peut changer la quantité visée : le coefficient ne se compare alors pas automatiquement au coefficient causal du générateur."),
      p(class = "small text-muted", "Le biais d'estimation, sa précision Monte-Carlo et la couverture sont présentés ci-dessous. La dispersion des estimations tend à diminuer avec N; elle ne mesure pas à elle seule la validité causale du modèle."))
  })
  output$rep_param <- renderTable({
    x <- repl_valide(); a <- x$parameter_summary
    validate(need(!is.null(a) && nrow(a), "Aucune synthèse de paramètres disponible."))
    simple <- data.frame(Chemin = paste(lib(a$de), "→", lib(a$vers)), `β cible` = fr(a$target_beta, 3), `β moyen` = fr(a$mean_beta, 3),
      `Rejet de H₀` = fr(a$power, 3), `Couverture IC 95 %` = fr(a$coverage, 3), check.names = FALSE)
    if (!isTRUE(input$rep_details)) return(simple)
    data.frame(simple, `b cible` = frd(a$target_b, dec_se(a$empirical_sd_b) + 1L), `b moyen` = frd(a$mean_b, dec_se(a$empirical_sd_b) + 1L),
      `Biais de b` = frd(a$bias_b, dec_se(a$empirical_sd_b) + 1L), `Erreur MC du biais` = fr(a$mcse_bias_b, 3),
      `Erreur MC du rejet` = fr(a$power_mcse, 3), `Erreur MC couverture` = fr(a$coverage_mcse, 3),
      Valides = a$valid, Échecs = a$failed, check.names = FALSE)
  }, digits = 3)
  output$rep_ind <- renderTable({
    x <- repl_valide(); a <- x$indirect_summary
    validate(need(!is.null(a) && nrow(a), "Le modèle ne fournit pas d'effet indirect pour cette synthèse."))
    simple <- data.frame(Paire = paste(lib(a$cause), "→", lib(a$effet)), `Indirect cible (b)` = fr(a$target, 3), `Indirect moyen (b)` = fr(a$mean, 3),
      `Rejet de H₀` = fr(a$power, 3), `Couverture IC 95 %` = fr(a$coverage, 3), check.names = FALSE)
    if (!isTRUE(input$rep_details)) return(simple)
    data.frame(simple, Biais = fr(a$bias, 3), `Erreur MC du biais` = fr(a$mcse_bias, 3),
      `Erreur MC du rejet` = fr(a$power_mcse, 3), Valides = a$valid, Échecs = a$failed, check.names = FALSE)
  }, digits = 3)
  output$rep_ind_methode <- renderUI({
    x <- repl_valide(); a <- x$indirect_summary; if (is.null(a) || !nrow(a)) return(NULL)
    p(class = "small text-muted", paste0("Effets indirects en unités originales (b). Méthode : ", paste(unique(a$method), collapse = " ; "),
      ". Ces intervalles de planification ne remplacent pas le bootstrap d'une analyse individuelle."))
  })

  # ── Vérité ──
  comparaison_vrai <- reactive({
    validate(need(!import_mode(), "Aucun modèle générateur connu n'est attribué aux données importées."))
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
    svg_diagramme(vars_diagramme(), cv$tous, interactif = FALSE, vrai = cv$statut, masques = masques(),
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
    tagList(p(sprintf("Votre graphe partage %d des %d flèches du générateur, en ajoute %d et en omet %d. Cette comparaison graphique est descriptive : des graphes différents peuvent représenter la même covariance, et leurs coefficients peuvent viser des quantités différentes.",
              n[["juste"]], nrow(sc()$vrai), n[["superflue"]], n[["manquante"]])),
      if (length(masques())) div(class = "verdict-acceptable", sprintf(
        "Variables non mesurées : %s. L'omission peut changer la quantité représentée par les autres flèches. Avant d'interpréter un écart comme un biais, précisez l'effet visé et les hypothèses causales.",
        paste(lib(masques()), collapse = ", "))))
  }))

  # ── Rapport ──
  # ── Journal des décisions et rapport ──
  observeEvent(input$consigner_decision, {
    texte <- trimws(input$decision_note)
    if (!nzchar(texte)) { showNotification("Écrivez la décision ou sa justification avant de la consigner.", type = "warning"); return() }
    decisions(rbind(decisions(), data.frame(date = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), decision = texte,
      data_id = cle_donnees(), model_id = signature_analyse(), stringsAsFactors = FALSE)))
    updateTextAreaInput(session, "decision_note", value = "")
  })
  output$journal_decisions <- renderTable({
    d <- decisions(); if (!nrow(d)) return(NULL)
    data.frame(Date = d$date, Décision = d$decision, Données = substr(d$data_id, 1, 10), check.names = FALSE)
  })
  tab_html <- function(df, align = NULL) {
    al <- if (is.null(align)) rep("left", ncol(df)) else align
    tags$table(class = "table table-sm rapport-tab",
      tags$thead(tags$tr(lapply(seq_along(df), function(j) tags$th(style = sprintf("text-align:%s", al[j]), names(df)[j])))),
      tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(seq_along(df), function(j)
        tags$td(style = sprintf("text-align:%s", al[j]), as.character(df[i, j])))))))
  }
  rapport_html <- reactive({
    r <- res(); req(r$ok); cf <- coefs(); fm <- r$fm; lec <- lecture_ajustement(fm)
    d <- donnees_eff(); v <- r$vars; en <- unique(r$edges$vers); ex <- setdiff(unique(r$edges$de), en)
    k <- length(ex); pp <- length(v); infos <- fm[["npar"]] + fm[["df"]]
    meta <- donnees_appliquees()$meta; opt <- options_estimation()
    type <- if (length(r$arcs_bow)) "sans boucle dirigée, avec flèche et covariance résiduelle pour une même paire; contrôle numérique d'identification locale satisfait, sans garantie d'unicité globale"
            else if (nrow(r$covs)) "sans boucle dirigée, avec covariances résiduelles" else "sans boucle dirigée, erreurs non corrélées dans la spécification"
    nar <- function(x) ifelse(is.na(x), "—", x)
    # Coefficients
    dc <- dec_se(cf$se)
    tc <- data.frame(Chemin = paste(lib(cf$de), "→", lib(cf$vers)), b = frd(cf$b, dc),
                     `IC 95 % de b` = sprintf("[%s ; %s]", frd(cf$ci_lower, dc), frd(cf$ci_upper, dc)), `E.-T.` = frd(cf$se, dc), z = nar(fr(cf$z)),
                     p = nar(fp(cf$p)), `β` = nar(fr(cf$beta)), check.names = FALSE)
    pe_cv <- r$pe[r$pe$op == "~~" & r$pe$lhs != r$pe$rhs & r$pe$lhs %in% en & r$pe$rhs %in% en, ]
    if (nrow(pe_cv)) tc <- rbind(tc, data.frame(Chemin = paste("Erreurs", lib(pe_cv$lhs), "↔", lib(pe_cv$rhs)), b = frd(pe_cv$est, dec_se(pe_cv$se)),
      `IC 95 % de b` = sprintf("[%s ; %s]", frd(pe_cv$ci.lower, dec_se(pe_cv$se)), frd(pe_cv$ci.upper, dec_se(pe_cv$se))), `E.-T.` = frd(pe_cv$se, dec_se(pe_cv$se)), z = nar(fr(pe_cv$z)),
      p = nar(fp(pe_cv$pvalue)), `β` = paste("r =", nar(fr(pe_cv$std.all))), check.names = FALSE))
    # Résidus et pistes
    ix <- which(lower.tri(r$rc), arr.ind = TRUE); vr <- r$rc[ix]; o <- head(order(-abs(vr)), 3)
    rn <- rownames(r$rc)
    tres <- data.frame(Paire = paste(lib(rn[ix[o, 2]]), "–", lib(rn[ix[o, 1]])), `Résidu` = fr(vr[o]),
                       z = if (is.null(r$rz)) "—" else nar(fr(r$rz[cbind(rn[ix[o, 1]], rn[ix[o, 2]])], 2)), check.names = FALSE)
    mi <- r$mi; mi <- if (is.null(mi)) NULL else head(mi[mi$mi >= 3.84, ], 3)
    # Effets (s'ils ont été calculés pour ce modèle)
    e <- eff_observe()
    e_ok <- resultat_courant_workflow(e, signature_eff()) && isTRUE(attr(e, "diagnostics")$valid)
    if (e_ok) e <- ordonner_effets(e, attr(e, "edges"))
    # Historique et comparaisons
    j <- journal(); m <- memo(); ok_m <- if (import_mode()) NULL else reussies()[[input$scen]]
    tagList(
      h3(sprintf("Analyse des chemins — %s", sc()$titre)),
      p(class = "text-muted", sprintf("Rapport produit par simPath le %s.", format(Sys.Date(), "%d/%m/%Y"))),
      p(sc()$histoire),

      h4("1. Données"),
      p(sprintf("%s, %d variables observées.%s",
                if (pub()) sprintf("N = %d observations synthétiques calibrées sur la matrice publiée (%s)", nrow(d), sc()$publie$source)
                else if (import_mode()) sprintf("N = %d observations importées", nrow(d))
                else sprintf("N = %d observations simulées (graine appliquée %d)", nrow(d), meta$seed), length(v),
                if (length(masques())) sprintf(" Variables non mesurées dans cette étude : %s.", paste(lib(masques()), collapse = ", ")) else "")),
      p(sprintf("N analysé : %d. Identifiant des données analysées : %s. Estimateur : %s. Traitement des manquants : %s.", r$n, cle_donnees(), opt$estimator, opt$missing)),
      if (anyNA(d)) p("Les descriptifs utilisent les valeurs disponibles; les corrélations descriptives utilisent les paires disponibles. Ils ne remplacent pas la procédure d'estimation choisie."),
      tab_html(data.frame(Variable = lib(names(d)), Moyenne = fr(colMeans(d, na.rm = TRUE)), `Écart-type` = fr(sapply(d, sd, na.rm = TRUE)), check.names = FALSE), c("left", "right", "right")),
      { R <- cor_descriptive_workflow(d); R[upper.tri(R, diag = TRUE)] <- NA
        tab_html(cbind(Variable = lib(names(d)), as.data.frame(apply(R, 2, function(x) ifelse(is.na(x), "", fr(x))), check.names = FALSE)) |>
                   setNames(c("Corrélations", lib(names(d)))), c("left", rep("right", ncol(d)))) },

      h4("2. Modèle"),
      svg_diagramme(vars_diagramme(), edges_eff(), coefs_aff(cf), r$r2, interactif = FALSE, masques = masques(), rexo = cor_modele_workflow(r),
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
        tab_html(data.frame(`Étape` = seq_len(nrow(j)), Modification = j$quoi, `N analysé` = j$n,
                            Données = substr(j$cle, 1, 10), Options = paste(j$estimator, j$missing, sep = "/"),
                            `χ² (ddl)` = ifelse(is.na(j$chisq), "—", sprintf("%s (%d)", fr(j$chisq, 1), as.integer(j$df))),
                            CFI = ifelse(is.na(j$cfi), "—", fr(j$cfi, 3)), check.names = FALSE), c("right", "left", "right", "left", "left", "right", "right"))),
      if (nrow(decisions())) tagList(h5("Décisions et justifications consignées"),
        tab_html(data.frame(Date = decisions()$date, Décision = decisions()$decision, Données = substr(decisions()$data_id, 1, 10), check.names = FALSE))),
      p(class = "text-muted", em("Toute modification guidée par les résidus ou les indices de modification doit être signalée comme telle et confirmée sur d'autres données.")),

      h4("4. Ajustement global"),
      tab_html(data.frame(Indice = c("χ² (ddl)", "p", "CFI", "RMSEA [IC 90 %]", "SRMR"),
        Valeur = c(sprintf("%s (%d)", fr(fm[["chisq"]]), as.integer(fm[["df"]])), if (fm[["df"]] > 0) fp(fm[["pvalue"]]) else "—",
                   fr(fm[["cfi"]], 3), sprintf("%s [%s ; %s]", fr(fm[["rmsea"]], 3), fr(fm[["rmsea.ci.lower"]], 3), fr(fm[["rmsea.ci.upper"]], 3)), fr(fm[["srmr"]], 3)),
        `Repère` = c("—", "> 0,05", "≥ 0,95", "≤ 0,06", "≤ 0,08"), check.names = FALSE), c("left", "right", "right")),
      p(lec$texte),
      if (length(r$warnings)) p(strong("Avertissements du moteur : "), paste(unique(r$warnings), collapse = " ")),

      h4("5. Coefficients"),
      tab_html(tc, c("left", rep("right", 6))),
      if (nrow(pe_cv)) p(class = "small text-muted", "Dans les lignes Erreurs, la colonne b contient la covariance résiduelle dans les unités originales; r est la corrélation entre les termes d'erreur."),
      tab_html(data.frame(Variable = lib(names(r$r2)), `R²` = fr(r$r2), `Variance d'erreur standardisée (1 − R²)` = fr(r$err_var[names(r$r2)]), check.names = FALSE),
               c("left", "right", "right")),
      { i <- which.max(abs(cf$beta))
        p(sprintf("Le coefficient standardisé le plus grand en valeur absolue est %s → %s (β = %s). Cette observation n'est pas un test de différence entre coefficients. Chaque coefficient appartient à une équation structurelle dont les autres prédicteurs et les covariances résiduelles doivent être précisés; il ne se réduit pas toujours à une pente de régression conditionnelle observée.",
                  lib(cf$de[i]), lib(cf$vers[i]), fr(cf$beta[i]))) },

      h4("6. Diagnostic"),
      p("Plus grands résidus de corrélation (observée − reproduite) :"), tab_html(tres, c("left", "right", "right")),
      if (!is.null(mi) && nrow(mi)) tagList(p("Modifications suggérées (indice > 3,84) :"),
        tab_html(data.frame(Modification = ifelse(mi$op == "~", paste(lib(mi$rhs), "→", lib(mi$lhs)), paste("Erreurs", lib(mi$lhs), "↔", lib(mi$rhs))),
                            `Baisse du χ²` = fr(mi$mi, 1), `Valeur attendue` = fr(mi$sepc.all), check.names = FALSE), c("left", "right", "right")))
      else p("Aucun indice de modification ne dépasse 3,84."),

      h4("7. Effets standardisés (std.all) : directs, indirects et totaux"),
      if (e_ok) tagList(
        tab_html(data.frame(Cause = lib(e$cause), Effet = lib(e$effet), Direct = fr(e$direct, 3), Indirect = ifelse(e$a_indirect, fr(e$indirect, 3), "—"),
                            `IC 95 % indirect` = ifelse(e$a_indirect, sprintf("[%s ; %s]", fr(e$ind_lo, 3), fr(e$ind_hi, 3)), "—"),
                            Total = fr(e$total, 3), `IC 95 % total` = sprintf("[%s ; %s]", fr(e$tot_lo, 3), fr(e$tot_hi, 3)), check.names = FALSE), c("left", "left", rep("right", 5))),
        p(class = "small text-muted", sprintf("Intervalles bootstrap percentile : %d tirages demandés, %d valides et %d échecs. Graine %d. Résultat lié aux données et au modèle ci-dessus.",
          attr(e, "diagnostics")$attempted, attr(e, "diagnostics")$successful, attr(e, "diagnostics")$failed, attr(e, "seed"))))
      else { ep <- tryCatch(ordonner_effets(effets_ponctuels(r), r$edges), error = function(err) NULL)
        if (is.null(ep) || !nrow(ep)) p(class = "text-muted", em("Aucune paire reliée par un chemin causal."))
        else tagList(tab_html(data.frame(Cause = lib(ep$cause), Effet = lib(ep$effet), Direct = fr(ep$direct, 3),
            Indirect = ifelse(ep$a_indirect, fr(ep$indirect, 3), "—"), Total = fr(ep$total, 3), check.names = FALSE),
            c("left", "left", rep("right", 3))),
          p(class = "text-muted", em("Intervalles de confiance non calculés : lancez le bootstrap dans l'onglet Effets indirects pour les inclure ici."))) },

      if (length(m)) tagList(h4("8. Modèles mémorisés et comparabilité"),
        if (!memoires_comparables()) p(strong("Attention : ces mémoires ne partagent pas les mêmes données, variables ou options. Aucun classement global ni test entre toutes ces lignes n'est justifié.")),
        tab_html(do.call(rbind, lapply(names(m), function(nom) { a <- m[[nom]]; f <- a$fm
          data.frame(Modèle = nom, N = a$n, Données = substr(a$donnees, 1, 10), Options = paste(a$options$estimator, a$options$missing, sep = "/"),
                     `χ² (ddl)` = sprintf("%s (%d)", fr(f[["chisq"]]), as.integer(f[["df"]])), CFI = fr(f[["cfi"]], 3),
                     AIC = fr(f[["aic"]], 1), BIC = fr(f[["bic"]], 1), check.names = FALSE) })))),
      { z <- tryCatch(comparaison_courante(), error = function(e) NULL)
        if (!is.null(z)) tagList(h5("Comparaison sélectionnée"), p(paste(input$cmp1, " / ", input$cmp2)), p(z$message),
          if (length(z$warnings)) p(paste(unique(z$warnings), collapse = " ")),
          if (identical(z$type, "nested")) p(sprintf("Δχ² = %s, Δddl = %s, p %s; %s.", fr(z$statistic), z$df, fpe(z$pvalue), z$method))) },

      if (!is.null(ok_m) && any(ok_m)) tagList(h4("Missions réussies"),
        tags$ul(lapply(which(ok_m), function(i) tags$li(MISSIONS[[input$scen]][[i]]$texte)))),

      h4("Réserves"),
      tags$ul(tags$li("Le modèle exprime des hypothèses causales ; un bon ajustement ne les démontre pas, et des modèles équivalents s'ajustent exactement aussi bien."),
              if (k >= 2) tags$li("Modifier le bloc exogène peut changer plusieurs contraintes. Utilisez le comparateur pour examiner l'équivalence ; elle n'est pas garantie par le remplacement d'une covariance par une seule flèche."),
              if (length(masques())) tags$li("Des variables n'ont pas été mesurées : les coefficients des autres flèches peuvent absorber les chemins qui passaient par elles."),
              tags$li("L'erreur de mesure n'est pas modélisée séparément. Elle peut modifier les coefficients dans plusieurs directions, notamment avec plusieurs prédicteurs."),
              tags$li("L'ordre causal doit être justifié par le plan d'étude, la temporalité et les hypothèses. L'ajustement de ce modèle ne suffit pas à l'établir.")))
  })
  analyse_export <- reactive({
    r <- res(); validate(need(isTRUE(r$ok), "Une estimation valide est nécessaire pour exporter l'analyse."))
    e <- eff_observe()
    if (!resultat_courant_workflow(e, signature_eff()) || !isTRUE(attr(e, "diagnostics")$valid)) e <- NULL
    z <- repl_observe(); if (!resultat_courant_workflow(z, signature_rep())) z <- NULL
    dm <- donnees_appliquees()$meta; dm$original_data_id <- dm$data_id
    dm$data_id <- cle_donnees(); dm$variables <- names(donnees_eff()); dm$n_analyzed <- r$n
    scenario_export <- sc()
    scenario_export$vars <- vars_diagramme()
    list(data = donnees_eff(), data_meta = dm, scenario = scenario_export,
      model = list(edges = edges_eff(), covs = covs_eff(), variables = actives()),
      options = options_estimation(), fit = r, effects = e, replications = z,
      journal = journal(), decisions = decisions(), memo = memo(),
      comparaison = tryCatch(comparaison_courante(), error = function(e) NULL))
  })
  output$dl_dossier <- downloadHandler(
    filename = function() paste0("simPath_dossier_", format(Sys.Date(), "%Y%m%d"), ".zip"),
    content = function(file) exporter_dossier_simpath(file, analyse_export()))
  output$rapport <- renderUI(rapport_html())
  output$dl_rapport <- downloadHandler(
    filename = function() paste0("simPath_", if (import_mode()) "donnees" else input$scen, ".html"),
    content = function(file) writeLines(c("<!DOCTYPE html><html lang='fr'><head><meta charset='utf-8'><title>Rapport simPath</title>",
      "<style>body{font-family:Georgia,serif;max-width:900px;margin:2rem auto;line-height:1.5}", CSS, "</style></head><body>",
      as.character(rapport_html()), "</body></html>"), file, useBytes = TRUE))
}

shinyApp(ui, server)
