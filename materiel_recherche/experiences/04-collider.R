if(!requireNamespace("lavaan",quietly=TRUE))stop("Installer lavaan.")
fa<-grep("^--file=",commandArgs(),value=TRUE)
kit<-Sys.getenv("SIMPATH_KIT_ROOT",unset="")
if(!nzchar(kit)) {
 if(length(fa)) kit<-dirname(dirname(normalizePath(sub("^--file=","",fa[1]))))
 else if(file.exists("_outils.R"))kit<-normalizePath("..")
 else kit<-normalizePath(".")
}
source(file.path(kit,"experiences","_outils.R"),local=TRUE)

out<-ouvrir_sortie("04-collider");set.seed(2026112704)
n<-2000;x<-rnorm(n);y<-rnorm(n);z<-.7*x+.7*y+sqrt(.51)*rnorm(n)
d<-data.frame(x=x,y=y,z=z);selection<-z>quantile(z,.8)
f0<-lm(y~x,d);f1<-lm(y~x+z,d);f2<-lm(y~x,d,subset=selection)
res<-do.call(rbind,lapply(list(marginal=f0,conditionnel_Z=f1,selection_Z=f2),function(f) {
 s<-summary(f)$coefficients["x",];ic<-confint(f,"x")
 data.frame(n=nobs(f),b=s[1],se=s[2],p=s[4],IC_bas=ic[1],IC_haut=ic[2])
}))
res$analyse<-rownames(res);rownames(res)<-NULL
sauver(res,"comparaison.csv");sauver(d,"donnees-collider.csv");session();print(res)
png(file.path(out,"collider-conditionnement.png"),width=1200,height=600,res=140)
par(mfrow=c(1,2),mar=c(4,4,2,1));plot(x,y,pch=16,cex=.3,col="#2c7fb855",main="Population échantillonnée",xlab="X",ylab="Y")
abline(f0,col="#d95f02",lwd=2);plot(x[selection],y[selection],pch=16,cex=.5,col="#7b3fa088",main="Sélection sur Z élevé",xlab="X",ylab="Y");abline(f2,col="#d95f02",lwd=2);dev.off()
cat("X et Y sont indépendants dans le générateur; ajuster/sélectionner leur effet commun change l'association.\n")
