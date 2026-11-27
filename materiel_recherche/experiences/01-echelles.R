if(!requireNamespace("lavaan",quietly=TRUE))stop("Installer lavaan.")
fa<-grep("^--file=",commandArgs(),value=TRUE)
kit<-Sys.getenv("SIMPATH_KIT_ROOT",unset="")
if(!nzchar(kit)) {
 if(length(fa)) kit<-dirname(dirname(normalizePath(sub("^--file=","",fa[1]))))
 else if(file.exists("_outils.R"))kit<-normalizePath("..")
 else kit<-normalizePath(".")
}
source(file.path(kit,"experiences","_outils.R"),local=TRUE)

out<-ouvrir_sortie("01-echelles");set.seed(2026112701)
x<-rnorm(400,50,10);z<-rnorm(400);y<-20+.7*x+2*z+rnorm(400,0,5)
d<-data.frame(x=x,z=z,y=y);d$x_dizaines<-d$x/10
m1<-lm(y~x+z,data=d);m2<-lm(y~x_dizaines+z,data=d)
f1<-ajuster("y~x+z\nx~~z",d);f2<-ajuster("y~x_dizaines+z\nx_dizaines~~z",d)
stopifnot(valide(f1),valide(f2))
p1<-lavaan::parameterEstimates(f1,standardized=TRUE);p2<-lavaan::parameterEstimates(f2,standardized=TRUE)
b1<-p1[p1$lhs=="y"&p1$op=="~"&p1$rhs=="x",];b2<-p2[p2$lhs=="y"&p2$op=="~"&p2$rhs=="x_dizaines",]
res<-data.frame(analyse=c("lm original","SEM original","SEM X/10"),b=c(coef(m1)["x"],b1$est,b2$est),
 beta=c(coef(m1)["x"]*sd(x)/sd(y),b1$std.all,b2$std.all))
stopifnot(abs(b2$est-10*b1$est)<1e-5,abs(b1$std.all-b2$std.all)<1e-5,
 max(abs(fitted(m1)-fitted(m2)))<1e-10)
sauver(res,"coefficients.csv");session();print(res)
cat("Même relation, unités différentes. Les tests z ML et t OLS peuvent différer.\n")
