if(!requireNamespace("lavaan",quietly=TRUE))stop("Installer lavaan.")
fa<-grep("^--file=",commandArgs(),value=TRUE)
kit<-Sys.getenv("SIMPATH_KIT_ROOT",unset="")
if(!nzchar(kit)) {
 if(length(fa)) kit<-dirname(dirname(normalizePath(sub("^--file=","",fa[1]))))
 else if(file.exists("_outils.R"))kit<-normalizePath("..")
 else kit<-normalizePath(".")
}
source(file.path(kit,"experiences","_outils.R"),local=TRUE)

out<-ouvrir_sortie("03-annulation");set.seed(2026112703)
x<-rnorm(500);m<-.6*x+sqrt(.64)*rnorm(500);y<--.3*x+.5*m+rnorm(500)
d<-data.frame(x=x,m=m,y=y)
B<-as.integer(Sys.getenv("SIMPATH_EXPERIENCE_B","1000"));stopifnot(B>=20)
model<-"m~a*x\ny~b*m+cp*x\nindirect:=a*b\ntotal:=cp+a*b"
fit<-ajuster(model,d,se="bootstrap",bootstrap=B);stopifnot(valide(fit))
pe<-lavaan::parameterEstimates(fit,ci=TRUE,boot.ci.type="perc",standardized=TRUE)
res<-pe[pe$op%in%c("~",":="),c("lhs","op","rhs","est","se","ci.lower","ci.upper","std.all")]
sauver(res,"effets-IC-percentile.csv");sauver(data.frame(a=.6,b=.5,direct=-.3,indirect=.3,total=0,B=B),"parametres-definis.csv")
session();print(res)
cat("La paire X–Y reste dans le tableau même si son effet total est nul ou proche de zéro.\n")
