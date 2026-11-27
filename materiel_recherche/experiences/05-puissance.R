if(!requireNamespace("lavaan",quietly=TRUE))stop("Installer lavaan.")
fa<-grep("^--file=",commandArgs(),value=TRUE)
kit<-Sys.getenv("SIMPATH_KIT_ROOT",unset="")
if(!nzchar(kit)) {
 if(length(fa)) kit<-dirname(dirname(normalizePath(sub("^--file=","",fa[1]))))
 else if(file.exists("_outils.R"))kit<-normalizePath("..")
 else kit<-normalizePath(".")
}
source(file.path(kit,"experiences","_outils.R"),local=TRUE)

out<-ouvrir_sortie("05-puissance");set.seed(2026112705)
R<-as.integer(Sys.getenv("SIMPATH_EXPERIENCE_R","200"));stopifnot(R>=10)
Ns<-c(80L,200L,500L);model<-"m~a*x\ny~b*m+cp*x\nindirect:=a*b"
details<-list();k<-0L
for(n in Ns) for(i in seq_len(R)) {
 x<-rnorm(n);m<-.6*x+.8*rnorm(n);y<-.45*m+.2*x+sqrt(.6495)*rnorm(n)
 fit<-tryCatch(suppressWarnings(ajuster(model,data.frame(x=x,m=m,y=y))),error=function(e)NULL)
 ok<-valide(fit)
 for(eff in c("direct","indirect")) {
  k<-k+1L;true<-if(eff=="direct").2 else .6*.45
  row<-data.frame(N=n,replication=i,effet=eff,valide=ok,cible=true,est=NA_real_,se=NA_real_,p=NA_real_,lo=NA_real_,hi=NA_real_)
  if(ok) {
   pe<-lavaan::parameterEstimates(fit,ci=TRUE)
   z<-if(eff=="direct") pe[pe$label=="cp"&pe$op=="~",] else pe[pe$lhs=="indirect"&pe$op==":=",]
   row[c("est","se","p","lo","hi")]<-z[c("est","se","pvalue","ci.lower","ci.upper")]
  }
  details[[k]]<-row
 }
}
d<-do.call(rbind,details);sauver(d,"replications.csv")
res<-do.call(rbind,lapply(split(d,list(d$N,d$effet),drop=TRUE),function(z) {
 zz<-z[z$valide&is.finite(z$se)&z$se>0,];r<-nrow(zz)
 pow<-if(r)mean(zz$p<.05)else NA_real_;cov<-if(r)mean(zz$lo<=zz$cible&zz$hi>=zz$cible)else NA_real_
 ci_pow<-if(r)binom.test(sum(zz$p<.05),r)$conf.int else c(NA_real_,NA_real_)
 data.frame(N=z$N[1],effet=z$effet[1],tentatives=nrow(z),valides=r,echecs=nrow(z)-r,
 puissance=pow,IC_MC_bas=ci_pow[1],IC_MC_haut=ci_pow[2],MCSE_puissance=if(r)sqrt(pow*(1-pow)/r)else NA_real_,
 couverture=cov,MCSE_couverture=if(r)sqrt(cov*(1-cov)/r)else NA_real_,
 biais=if(r)mean(zz$est-zz$cible)else NA_real_,largeur_IC=if(r)mean(zz$hi-zz$lo)else NA_real_)
}))
rownames(res)<-NULL;sauver(res,"synthese.csv");session();print(res)
cat("Tests bilatéraux z et IC delta propres à chaque réplication. Pas de puissance du χ²global : modèle saturé.\n")
