# Référence recalculable enseignant, sans règle de notation fondée sur les p.
if(!requireNamespace("lavaan",quietly=TRUE))stop("Installer lavaan")
fa<-grep("^--file=",commandArgs(),value=TRUE)
ens<-if(length(fa))dirname(normalizePath(sub("^--file=","",fa[1])))else getwd()
if(!file.exists(file.path(ens,"modele-reference.lav"))) ens<-normalizePath("enseignant")
kit<-normalizePath(file.path(ens,".."));out<-file.path(ens,"resultats-reference")
dir.create(out,recursive=TRUE,showWarnings=FALSE)
initial<-paste(readLines(file.path(kit,"etudiant","modele-initial.lav")),collapse="\n")
reference<-paste(readLines(file.path(ens,"modele-reference.lav")),collapse="\n")
fits<-list()
for(nom in c("developpement","validation")) {
 d<-read.csv(file.path(kit,"etudiant",paste0(nom,".csv")),na.strings="")
 for(m in c("initial","reference")) {
  fit<-lavaan::sem(if(m=="initial")initial else reference,data=d,estimator="MLR",missing="fiml",
    fixed.x=FALSE,meanstructure=TRUE,auto.cov.y=FALSE)
  stopifnot(lavaan::lavInspect(fit,"converged"),lavaan::lavInspect(fit,"post.check"))
  fits[[paste(nom,m,sep="_")]]<-fit
  write.csv(lavaan::parameterEstimates(fit,standardized=TRUE,ci=TRUE),file.path(out,paste0(nom,"_",m,"_parametres.csv")),row.names=FALSE)
  fm<-lavaan::fitMeasures(fit)
  write.csv(data.frame(indice=names(fm),valeur=as.numeric(fm)),file.path(out,paste0(nom,"_",m,"_ajustement.csv")),row.names=FALSE)
 }
 # La comparaison robuste est déléguée à lavaan; ne pas soustraire les χ² robustes.
 capture.output(lavaan::lavTestLRT(fits[[paste0(nom,"_initial")]],fits[[paste0(nom,"_reference")]]),
  file=file.path(out,paste0(nom,"_comparaison.txt")))
}
capture.output(sessionInfo(),file=file.path(out,"session-info.txt"))
cat("Référence recalculée dans",normalizePath(out),"\n")
