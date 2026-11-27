# Générateur enseignant. Ne pas distribuer avant le débriefing.
# Deux cohortes indépendantes; tirage aléatoire gaussien; manquants MAR conditionnels
# à Charge_T1 ou Autonomie_T1 observées. Ne pas lire cette hypothèse comme un fait
# que l'étudiant pourrait démontrer à partir du seul CSV.
file_arg <- grep("^--file=",commandArgs(),value=TRUE)
ens <- if(length(file_arg)) dirname(normalizePath(sub("^--file=","",file_arg[1]))) else getwd()
if(!dir.exists(file.path(ens,"..","etudiant"))) {
 if(dir.exists("enseignant")) ens<-normalizePath("enseignant") else stop("Lancer depuis le kit.")
}
kit <- normalizePath(file.path(ens,"..")); dir.create(file.path(ens,"donnees_completes"),showWarnings=FALSE)
generer <- function(n,seed) {
 set.seed(seed)
 Charge <- rnorm(n); Autonomie <- -.2*Charge+sqrt(.96)*rnorm(n)
 Stress <- .5*Charge-.3*Autonomie+sqrt(.6)*rnorm(n)
 # Var(.55*S+.15*C)=.4174 car Cov(S,C)=.56.
 Epuisement <- .55*Stress+.15*Charge+sqrt(1-.4174)*rnorm(n)
 # Cov(E,A)=-.25 => Var(.5*E-.2*A)=.34.
 Intention <- .5*Epuisement-.2*Autonomie+sqrt(.66)*rnorm(n)
 complet <- data.frame(Charge_T1=40+10*Charge,Autonomie_T1=50+12*Autonomie,
  Stress_T2=30+8*Stress,Epuisement_T3=25+7*Epuisement,Intention_T4=50+15*Intention)
 d<-complet
 d$Epuisement_T3[runif(n)<plogis(-2.8+.3*Autonomie)]<-NA_real_
 d$Intention_T4[runif(n)<plogis(-2.8+.4*Charge)]<-NA_real_
 list(complet=complet,observe=d)
}
spec<-data.frame(nom=c("developpement","validation"),n=c(600L,600L),seed=c(2026112701L,2026112702L))
for(i in seq_len(nrow(spec))) {
 z<-generer(spec$n[i],spec$seed[i])
 write.csv(z$observe,file.path(kit,"etudiant",paste0(spec$nom[i],".csv")),row.names=FALSE,na="")
 write.csv(z$complet,file.path(ens,"donnees_completes",paste0(spec$nom[i],"_complet.csv")),row.names=FALSE)
}
write.csv(spec,file.path(ens,"parametres-generation.csv"),row.names=FALSE)
f<-file.path(kit,"etudiant",paste0(spec$nom,".csv"))
write.csv(data.frame(fichier=basename(f),md5=unname(tools::md5sum(f))),file.path(ens,"empreintes-donnees.csv"),row.names=FALSE)
capture.output(sessionInfo(),file=file.path(ens,"session-generation.txt"))
cat("Deux cohortes indépendantes générées, chacune600 observations.\n")
