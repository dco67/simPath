if(!requireNamespace("lavaan",quietly=TRUE))stop("Installer lavaan.")
fa<-grep("^--file=",commandArgs(),value=TRUE)
kit<-Sys.getenv("SIMPATH_KIT_ROOT",unset="")
if(!nzchar(kit)) {
 if(length(fa)) kit<-dirname(dirname(normalizePath(sub("^--file=","",fa[1]))))
 else if(file.exists("_outils.R"))kit<-normalizePath("..")
 else kit<-normalizePath(".")
}
source(file.path(kit,"experiences","_outils.R"),local=TRUE)

out<-ouvrir_sortie("02-saturation");set.seed(2026112702)
x<-rnorm(400);m<-.6*x+rnorm(400);y<-.2*x+.5*m+rnorm(400);d<-data.frame(x=x,m=m,y=y)
models<-list(ordre_XMY="m~x\ny~x+m",ordre_YMX="m~y\nx~y+m",chaine="m~x\ny~m")
fits<-lapply(models,ajuster,d=d);stopifnot(all(vapply(fits,valide,logical(1))))
res<-do.call(rbind,lapply(names(fits),function(n) {
 f<-lavaan::fitMeasures(fits[[n]],c("chisq","df","pvalue","cfi","rmsea","srmr"))
 data.frame(modele=n,t(as.matrix(f)),check.names=FALSE)
}))
stopifnot(res$df[1]==0,res$df[2]==0,res$df[3]>0)
sauver(res,"ajustements.csv");session();print(res)
cat("Un ajustement saturé ne décide pas du sens causal; ses paramètres peuvent être estimés.\n")
