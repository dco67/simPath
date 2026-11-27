if(!requireNamespace("lavaan",quietly=TRUE))stop("Installer lavaan.")
fa<-grep("^--file=",commandArgs(),value=TRUE)
kit<-Sys.getenv("SIMPATH_KIT_ROOT",unset="")
if(!nzchar(kit)) {
 if(length(fa)) kit<-dirname(dirname(normalizePath(sub("^--file=","",fa[1]))))
 else if(file.exists("_outils.R"))kit<-normalizePath("..")
 else kit<-normalizePath(".")
}
source(file.path(kit,"experiences","_outils.R"),local=TRUE)

out<-ouvrir_sortie("06-explorer-valider")
gen<-function(seed) {
 set.seed(seed);n<-180;p<-42
 X<-matrix(rnorm(n*p),n,p);colnames(X)<-paste0("X",seq_len(p))
 d<-as.data.frame(X);d$Y<-.4*d$X1-.3*d$X2+rnorm(n);d
}
A<-gen(2026112706);B<-gen(2026112707)
base<-c("X1","X2");candidats<-paste0("X",3:42)
# Quarante candidats nuls sont annoncés dans cette expérience de sélection.
tests<-do.call(rbind,lapply(candidats,function(v) {
 fit<-lm(reformulate(c(base,v),"Y"),A);s<-summary(fit)$coefficients[v,]
 data.frame(variable=v,b=s[1],t=s[3],p=s[4])
}))
choix<-tests$variable[which.min(tests$p)]
fitA<-lm(reformulate(c(base,choix),"Y"),A);fitB<-lm(reformulate(c(base,choix),"Y"),B)
res<-do.call(rbind,lapply(list(developpement=fitA,validation=fitB),function(f) {
 s<-summary(f)$coefficients[choix,];ic<-confint(f,choix)
 data.frame(variable=choix,b=s[1],se=s[2],p=s[4],lo=ic[1],hi=ic[2])
}))
res$echantillon<-rownames(res);rownames(res)<-NULL
sauver(tests,"recherche-dans-A.csv");sauver(res,"decision-fixee-A-B.csv");session();print(res)
cat("Le chemin choisi est nul dans le générateur. Le résultatB est conservé quel qu'il soit.\n")
