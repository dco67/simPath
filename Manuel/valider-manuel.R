# Validation des sources et des références calculées du manuel.
# Depuis Manuel : Rscript valider-manuel.R [--rapide]
args <- commandArgs(trailingOnly=TRUE)
filearg <- grep("^--file=", commandArgs(), value=TRUE)
if(length(filearg)) setwd(dirname(normalizePath(sub("^--file=", "", filearg[1]))))
if("--rapide" %in% args) Sys.setenv(SIMPATH_MANUAL_PROFILE="smoke")
profil <- Sys.getenv("SIMPATH_MANUAL_PROFILE", "full")
stopifnot(profil %in% c("full", "smoke"))
cat("Validation du manuel — profil", profil, "\n")
pass <- function(x) cat("PASS", x, "\n")
read <- function(f) readLines(f, warn=FALSE, encoding="UTF-8")
stopifnot(file.exists("../global.R"), file.exists("moteur/global.R"))
stopifnot(identical(read("../global.R"), read("moteur/global.R")))
pass("copie du moteur identique à celle de l'application")

# Les chemins QMD configurés dans le livre doivent tous exister.
yml <- read("_quarto.yml")
qmd <- trimws(sub("^\\s*-\\s*", "", grep("^\\s*-\\s+.*\\.qmd\\s*$", yml, value=TRUE)))
stopifnot(length(qmd)==22L, all(file.exists(qmd)))
stopifnot(!anyDuplicated(qmd))
for(f in qmd) {
 txt <- read(f)
 # Analyse syntaxique du code réellement exécuté par knitr.
 inside <- FALSE; code <- character(); start <- 0L
 for(i in seq_along(txt)) {
  if(!inside && grepl("^```\\{r(?:[ ,}])",txt[i],perl=TRUE)) {
   inside<-TRUE;code<-character();start<-i
  } else if(inside && grepl("^```\\s*$",txt[i])) {
   tryCatch(parse(text=code),error=function(e)stop(f,":",start,": ",conditionMessage(e)))
   inside<-FALSE
  } else if(inside)code<-c(code,txt[i])
 }
 if(inside)stop("Bloc R non fermé : ",f)
 # Captures de l'application (décembre 2026) : chaque image citée doit exister.
 caps <- regmatches(txt, regexpr("images/app/[A-Za-z0-9_]+\\.png", txt))
 manquantes <- caps[!file.exists(file.path(dirname(f), caps))]
 if(length(manquantes)) stop(f, " : captures introuvables : ", paste(unique(manquantes), collapse=", "))
 n_captures <- (if(exists("n_captures")) n_captures else 0L) + length(caps)
}
pass(paste(length(qmd),"fichiers du livre présents et blocs R syntaxiquement valides"))
pass(paste(n_captures,"captures de l'application citées, toutes présentes"))

# Les calculs réels sont nécessaires pour vérifier les tableaux, pas seulement
# leur syntaxe. _common.R utilise un cache lié aux sources et au profil.
source("_common.R")
stopifnot(identical(REF$versions$profil,profil))
stopifnot(REF$versions$B_boot==if(profil=="full")1000L else 50L)
valid_names <- c("re_dep","re_plus","re_vrai","re_sat","fo_dep","fo_vrai",
                 "pl_dep","pl_vrai","tr_dep","tr_vrai","be_dep","be_cov","be_fl","be_fl2")
for(nm in valid_names)stopifnot(isTRUE(REF[[nm]]$ok))
pass(paste(length(valid_names),"analyses de référence valides"))

# Régression critique : TRUE scalaire ne doit pas réduire l'IC à une ligne.
a <- format_ic(c(.1,.3),c(.2,.4),TRUE)
stopifnot(identical(a,c("[0,100 ; 0,200]","[0,300 ; 0,400]")))
stopifnot(identical(format_ic(c(.1,.3),c(.2,.4),c(TRUE,FALSE)),c(a[1],"—")))
e <- REF$fo_eff[order(-abs(REF$fo_eff$total)),]
a <- format_ic(e$tot_lo,e$tot_hi,TRUE)
stopifnot(length(a)==nrow(e))
for(i in seq_len(nrow(e)))stopifnot(identical(a[i],format_ic(e$tot_lo[i],e$tot_hi[i])))
pass("IC vectoriels du tableau des effets : chaque ligne conserve ses bornes")

# La convention de vraisemblance inclut les moyennes et le bloc exogène.
for(nm in c("re_dep","re_plus","re_sat","fo_vrai","pl_vrai","be_cov")) {
 r<-REF[[nm]];p<-ncol(r$d)
 stopifnot(isTRUE(all.equal(fm(r,"npar")+fm(r,"df"),p*(p+1)/2+p,tolerance=1e-7)))
}
pass("comptage conjoint des moments, paramètres et degrés de liberté")
r<-REF$re_plus
b_lm<-coef(lm(Reussite~Effort+SSE,data=r$d))[c("Effort","SSE")]
cf<-r$cf[r$cf$vers=="Reussite",]
b_sem<-setNames(cf$b,cf$de)[names(b_lm)]
stopifnot(max(abs(b_lm-b_sem))<1e-6)
pass("pentes b du tableau dans les unités originales, concordance avec la régression")

# Les six expériences et les ressources du projet doivent rester disponibles.
kit<-"../materiel_recherche"
req<-c("etudiant/developpement.csv","etudiant/validation.csv","etudiant/dictionnaire.csv",
       "etudiant/ENONCE.md","etudiant/analyser-projet.R","enseignant/CORRIGE.md",
       "enseignant/GRILLE-100.md","enseignant/generer-donnees.R","executer-experiences.R")
stopifnot(all(file.exists(file.path(kit,req))))
exps<-list.files(file.path(kit,"experiences"),pattern="^[0-9]{2}-.*\\.R$",full.names=TRUE)
stopifnot(length(exps)==6L)
for(f in c(exps,file.path(kit,req[grepl("\\.R$",req)])))parse(file=f)
da<-read.csv(file.path(kit,"etudiant/developpement.csv"))
db<-read.csv(file.path(kit,"etudiant/validation.csv"))
stopifnot(nrow(da)==600L,nrow(db)==600L,identical(names(da),names(db)),!identical(da,db))
pass("kit de transfert : deux échantillons distincts et six expériences présentes")
cat("R",as.character(getRversion()),"; lavaan",as.character(packageVersion("lavaan")),"\n")
cat("Validation des sources et références terminée. La compilation Quarto et la vérification visuelle restent distinctes.\n")
