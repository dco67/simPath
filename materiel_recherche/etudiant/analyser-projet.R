# Analyse du projet : aucune sélection automatique de chemins.
if (!requireNamespace("lavaan",quietly=TRUE)) stop("Installer lavaan.")
args <- commandArgs(trailingOnly=TRUE)
file_arg <- grep("^--file=",commandArgs(),value=TRUE)
script_dir <- if(length(file_arg)) dirname(normalizePath(sub("^--file=","",file_arg[1]))) else getwd()
if (!file.exists(file.path(script_dir,"developpement.csv"))) {
  if(file.exists("etudiant/developpement.csv")) script_dir <- normalizePath("etudiant")
  else stop("Lancer depuis materiel_recherche ou etudiant.")
}
validation <- "--validation" %in% args
nom <- if(validation) "validation" else "developpement"
model_file <- file.path(script_dir,if(validation) "modele-retenu.lav" else "modele-initial.lav")
if(!file.exists(model_file)) stop("Avant validation, fixer modele-retenu.lav et dater le protocole.")
d <- read.csv(file.path(script_dir,paste0(nom,".csv")),na.strings=c("","NA"))
model <- paste(readLines(model_file,warn=FALSE),collapse="\n")
out <- file.path(script_dir,"..","sorties",nom);dir.create(out,recursive=TRUE,showWarnings=FALSE)
write.csv(data.frame(variable=names(d),n_observe=sapply(d,function(x)sum(!is.na(x))),
 taux_manquant=sapply(d,function(x)mean(is.na(x))),moyenne=sapply(d,mean,na.rm=TRUE),
 ecart_type=sapply(d,sd,na.rm=TRUE)),file.path(out,"description.csv"),row.names=FALSE)
run <- function(estimator,missing) {
 fit <- lavaan::sem(model,data=d,estimator=estimator,missing=missing,
  fixed.x=FALSE,meanstructure=TRUE,auto.cov.y=FALSE)
 if(!isTRUE(lavaan::lavInspect(fit,"converged")) || !isTRUE(lavaan::lavInspect(fit,"post.check")))
   stop("Ajustement invalide : examiner les avertissements avant interprétation.")
 tag <- paste(estimator,missing,sep="_")
 write.csv(lavaan::parameterEstimates(fit,standardized=TRUE,ci=TRUE),
  file.path(out,paste0(tag,"_parametres.csv")),row.names=FALSE)
 fm <- lavaan::fitMeasures(fit)
 write.csv(data.frame(indice=names(fm),valeur=as.numeric(fm)),file.path(out,paste0(tag,"_ajustement.csv")),row.names=FALSE)
 saveRDS(fit,file.path(out,paste0(tag,"_modele.rds")))
 fit
}
# Analyse principale proposée : à modifier dans le protocole avant résultats.
principal <- run("MLR","fiml")
# Sensibilité : même modèle, autre information utilisée; ne pas lire la différence
# d'ajustement comme un test emboîté entre données différentes.
sensibilite <- run("MLR","listwise")
capture.output(sessionInfo(),file=file.path(out,"session-info.txt"))
file.copy(model_file,file.path(out,"modele-analyse.lav"),overwrite=TRUE)
cat("Analyse terminée :",normalizePath(out),"\n")
cat("Les IC des effets définis utilisent ici la méthode delta robuste, pas le bootstrap.\n")
