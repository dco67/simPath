# Tests scientifiques de non-regression, simPath 2.0.
# Depuis la racine du projet : Rscript --vanilla tests/test-statistics.R
# Une erreur arrete le processus avec un code non nul. Aucun resultat attendu
# n'est obtenu en recopiant le tableau des sorties de l'application.
args <- commandArgs(trailingOnly=TRUE)
root <- if(length(args))args[1] else "."
root <- normalizePath(root,mustWork=TRUE)
source(file.path(root,"global.R"))
passed <- 0L
test <- function(name, expr) {
  cat(name,"... ");force(expr);passed <<- passed+1L;cat("PASS\n")
}
near <- function(a,b,tol=1e-6) {
  if(length(a)!=length(b)||any(!is.finite(c(a,b)))||max(abs(as.numeric(a)-as.numeric(b)))>tol)
    stop("Ecart numerique : ",paste(as.numeric(a),collapse=",")," contre ",paste(as.numeric(b),collapse=","))
  invisible(TRUE)
}
ed <- function(x,y)data.frame(de=x,vers=y,stringsAsFactors=FALSE)
mom_data <- function(S,n=400) {
  set.seed(1807);d<-as.data.frame(MASS::mvrnorm(n,rep(0,nrow(S)),S,empirical=TRUE));names(d)<-colnames(S);d
}
checked <- function(...) {r<-ajuster_chemins(...);if(!r$ok)stop(r$msg);r}

test("Cinq scenarios : ML rapide = lavaan; b brut et ddl conserves",{
  for(k in c("reussite","plage","formation","travail","bienetre")) {
    sc<-SCENARIOS[[k]];d<-simuler_donnees(k,400,2026)
    for(e in list(sc$depart,sc$vrai[,c("de","vers")])) {
      r<-checked(d,e);q<-ajuste_rapide(cov(d),e,names(d),nrow(d));stopifnot(q$ok)
      near(coefs_fleches(r)$beta,q$beta,1e-5)
      near(coefs_fleches(r)$b,q$b,1e-5)
      near(r$fm[c("chisq","df","cfi","rmsea")],unlist(q[c("chisq","df","cfi","rmsea")]),1e-5)
      old<-lavaan::sem(paste(syntaxe_lavaan(e,names(d)),collapse="\n"),data=d,fixed.x=TRUE,meanstructure=FALSE,auto.cov.y=FALSE)
      oldp<-lavaan::parameterEstimates(old);idx<-match(paste(e$vers,"~",e$de),paste(oldp$lhs,oldp$op,oldp$rhs))
      near(coefs_fleches(r)$b,oldp$est[idx],1e-5);near(r$fm['df'],lavaan::fitMeasures(old,'df'))
    }
  }
})
test("N1 : diagramme, effets et changement d'unite concordent",{
  sc<-SCENARIOS$bienetre;d<-mom_data(cov_vraie(sc));e<-sc$depart
  r<-checked(d,e);eff<-decomposer_effets(d,e,B_boot=40,graine=23)
  cf<-coefs_fleches(r);j<-which(cf$de=="Sommeil"&cf$vers=="Concentration")
  z<-which(eff$cause=="Sommeil"&eff$effet=="Concentration")
  near(cf$beta[j],.4199426789315,1e-6);near(eff$direct[z],cf$beta[j],1e-8)
  dx<-d;dx$Concentration<-10*dx$Concentration
  rx<-checked(dx,e);near(coefs_fleches(rx)$beta,cf$beta,1e-5)
  near(coefs_fleches(rx)$b[j],10*cf$b[j],1e-5)
  stopifnot(attr(eff,"diagnostics")$valid,attr(eff,"bootstrap")$valid==40,
            attr(eff,"bootstrap")$failed==0,attr(eff,"bootstrap")$convention=="std.all")
})
test("N2 : ajout de fleche et sens reel de l'emboitement",{
  S<-matrix(.3,4,4);diag(S)<-1;dimnames(S)<-list(c("X1","X2","X3","Y"),c("X1","X2","X3","Y"))
  d<-mom_data(S);a<-ed(c("X1","X2","X3"),rep("Y",3));b<-rbind(a,ed("X1","X2"))
  fa<-checked(d,a);fb<-checked(d,b);c<-compare_modeles(fa,fb)
  stopifnot(emboites(a,b,vars=names(d))==2,c$ok,c$nested,c$restricted==2,c$df==1,c$statistic>0)
  near(c$statistic,21.8899598757,1e-5)
})
test("N3 : egalite accidentelle ne devient jamais equivalence",{
  S<-matrix(.5,3,3);diag(S)<-1;dimnames(S)<-list(c("X","M","Y"),c("X","M","Y"))
  d<-mom_data(S);a<-ed(c("X","M"),c("M","Y"));b<-ed(c("X","Y"),c("Y","M"))
  fa<-checked(d,a);fb<-checked(d,b);near(fa$fm['chisq'],fb$fm['chisq'],1e-6)
  c<-compare_modeles(fa,fb);stopifnot(c$type=="non_nested",!c$equivalent,is.na(c$statistic))
  saturated<-ed(c("X","Y"),c("M","M"))
  cs<-compare_modeles(fa,checked(d,saturated));stopifnot(cs$nested,cs$restricted==1,cs$df==1)
})
test("N4 : compensation exacte conserve direct et indirect",{
  S<-matrix(c(1,.5,0,.5,1,.375,0,.375,1),3,3);dimnames(S)<-list(c("X","M","Y"),c("X","M","Y"))
  e<-ed(c("X","M","X"),c("M","Y","Y"));ef<-decomposer_effets(mom_data(S),e,40,77)
  z<-ef[ef$cause=="X"&ef$effet=="Y",];stopifnot(nrow(z)==1)
  near(c(z$direct,z$indirect,z$total),c(-.25,.25,0),1e-6)
})
test("N5 : bow identifie accepte, bow non identifie refuse",{
  vars<-c("A","S","H","C");e<-ed(c("A","A","S","H"),c("S","H","C","C"))
  B<-matrice_B(e,c(.4,.35,.4,.3),vars);P<-diag(c(1,.84,.8775,.7));dimnames(P)<-list(vars,vars)
  P['S','C']<-P['C','S']<-.1;A<-solve(diag(4)-B);S<-A%*%P%*%t(A)
  r<-checked(mom_data(S),e,covs=data.frame(a="S",b="C"));stopifnot(length(r$arcs_bow)==1,r$diagnostic$identified)
  sc<-SCENARIOS$bienetre;de<-mom_data(cov_vraie(sc));bad<-rbind(sc$depart,ed("Sommeil","Humeur"))
  rb<-ajuster_chemins(de,bad,covs=vrai_cov(sc));stopifnot(!rb$ok,!rb$diagnostic$identified)
})
test("N6 : covariance indefinie rejetee malgre determinant positif",{
  Q<-matrix(c(1,.9,.9,0,.9,1,0,.9,.9,0,1,-.9,0,.9,-.9,1),4,4)
  stopifnot(det(Q)>0,!matrice_admissible(Q))
  dimnames(Q)<-list(c("A","B","C","D"),c("A","B","C","D"))
  q<-ajuste_rapide(Q,ed(c("A","B","C"),rep("D",3)),colnames(Q),400)
  stopifnot(!q$ok)
})
test("N7 : cible de population du candidat et equivalence structurale",{
  sc<-SCENARIOS$formation;er<-sc$vrai[,c("de","vers")]
  i<-which(er$de=="Heures"&er$vers=="Connaissances");er[i,]<-c("Connaissances","Heures")
  rel<-relation_modeles(sc$vrai[,c("de","vers")],er,sc$vars$nom)
  stopifnot(rel$type=="equivalent")
  z<-repliquer("formation",er,sc$vars$nom,n=100,R=12,graine=9,inference=FALSE)
  stopifnot(z$population_compatible,z$diagnostics$successful==12)
  near(z$reference_beta[i],.6,1e-7);near(z$vrai_beta,z$reference_beta)
  stopifnot(is.na(z$generator_beta[i]))
})
test("Bloc d'erreurs et orientation equivalente prouves structurellement",{
  sc<-SCENARIOS$bienetre;e<-sc$depart;arrow<-rbind(e,ed("Sommeil","Humeur"))
  rel<-relation_modeles(e,arrow,sc$vars$nom,vrai_cov(sc),COV_VIDE)
  stopifnot(rel$type=="equivalent")
  r<-checked(mom_data(cov_vraie(sc)),e,covs=vrai_cov(sc))
  near(r$err_cov$r,.45,1e-5)
})
test("MLR : difference robuste native et incomparabilite des options",{
  d<-simuler_donnees("formation",350,55);a<-SCENARIOS$formation$depart;b<-SCENARIOS$formation$vrai[,c("de","vers")]
  fa<-checked(d,a,estimator="MLR");fb<-checked(d,b,estimator="MLR")
  cc<-compare_modeles(fa,fb);native<-lavaan::lavTestLRT(fa$fit,fb$fit)
  nr<-tail(which(is.finite(native[['Chisq diff']])),1)
  stopifnot(cc$ok,cc$nested);near(cc$statistic,native[['Chisq diff']][nr],1e-8)
  stopifnot(compare_modeles(fa,checked(d,b,estimator="ML"))$type=="incomparable")
})
test("FIML : exogenes manquantes conservees et listwise explicite",{
  d<-simuler_donnees("formation",180,61);d$Heures[1:20]<-NA;d$Attitude[21:35]<-NA
  e<-SCENARIOS$formation$vrai[,c("de","vers")]
  f<-checked(d,e,missing="fiml");l<-checked(d,e,missing="listwise")
  stopifnot(f$n==180,l$n==145,f$n_input==180,f$missing_count==35,f$options$fixed.x==FALSE)
  rf<-checked(d,e,missing="fiml",estimator="MLR")
  stopifnot(rf$n==180,rf$options$estimator=="MLR")
  ef<-decomposer_effets(d,e,B_boot=6,graine=61,missing="fiml")
  stopifnot(attr(ef,"diagnostics")$valid,attr(ef,"bootstrap")$valid==6)
})
test("Echecs bootstrap comptabilises sans IC trompeur",{
  # Deux valeurs rares rendent certains reechantillons constants.
  d<-data.frame(X=c(rep(0,18),1,2),Y=c(seq(-.9,.8,length.out=18),1.2,2.7))
  ef<-decomposer_effets(d,ed("X","Y"),B_boot=80,graine=42)
  dg<-attr(ef,"diagnostics");stopifnot(dg$attempted==80,dg$failed>0,dg$successful+dg$failed==80)
  if(!dg$valid)stopifnot(all(is.na(ef$tot_lo)))
})
test("Planification : tests par replication, MCSE et couverture explicites",{
  sc<-SCENARIOS$formation;e<-sc$vrai[,c("de","vers")]
  z<-repliquer("formation",e,sc$vars$nom,n=100,R=10,graine=71,inference=TRUE)
  ps<-z$parameter_summary;stopifnot(nrow(ps)==4,nrow(z$indirect_summary)>0,z$diagnostics$failed==0)
  for(j in seq_len(nrow(e))) {
    valid<-is.finite(z$pvalue[,j]);p<-mean(z$pvalue[valid,j]<.05)
    near(ps$power[j],p);near(ps$power_mcse[j],sqrt(p*(1-p)/sum(valid)))
    stopifnot(ps$coverage[j]>=0,ps$coverage[j]<=1)
  }
  stopifnot(all(is.finite(z$indirect_summary$coverage)),all(z$indirect_summary$valid==10))
})
test("Arcs, MLR en simulation et incertitude Monte-Carlo aux bornes",{
  sc<-SCENARIOS$bienetre;d<-simuler_donnees("bienetre",160,62)
  r<-checked(d,sc$depart,covs=vrai_cov(sc))
  ef<-decomposer_effets(d,sc$depart,8,52,covs=vrai_cov(sc))
  stopifnot(attr(ef,"diagnostics")$valid,attr(ef,"diagnostics")$successful==8)
  cf<-coefs_fleches(r)
  for(i in seq_len(nrow(cf))) {
    j<-which(ef$cause==cf$de[i]&ef$effet==cf$vers[i]);near(ef$direct[j],cf$beta[i],1e-8)
  }
  sc<-SCENARIOS$formation
  z<-repliquer("formation",sc$vrai[,c("de","vers")],sc$vars$nom,100,3,17,inference=TRUE,estimator="MLR")
  stopifnot(z$diagnostics$successful==3,z$diagnostics$generator_successful==3,
            all(is.finite(z$parameter_summary$power)))
  p<-resume_proportion(rep(TRUE,3))
  stopifnot(p['lower']<1,p['upper']==1,p['mcse']==0)
})
test("Scenarios : depart et vrai modele estimes sans avertissement, erreurs-types disponibles",{
  # Garde-fou ajoute apres le defaut de Glaces et noyades (variances 1 : 90 000).
  for (k in names(SCENARIOS)) {
    sc<-SCENARIOS[[k]]
    for (n in if (is.null(sc$publie)) c(60,400) else NA) {
      d<-simuler_donnees(k,ifelse(is.na(n),100,n),graine=3)
      stopifnot(!diagnostic_echelles(d)$probleme)
      for (mod in c("depart","vrai")) {
        r<-ajuster_chemins(d,sc[[mod]][,c("de","vers")],sc$vars$nom,covs=if (mod=="vrai") sc$cov_err else NULL)
        if (!isTRUE(r$ok) || length(r$warnings) || !all(is.finite(r$pe$se[r$pe$op=="~"])))
          stop(sprintf("Scenario %s, modele %s, N = %s : %s", k, mod, n, paste(c(r$msg, r$warnings), collapse=" | ")))
      }
    }
  }
})
test("Echelles tres differentes : diagnostic, message et remede",{
  set.seed(3); n<-300; x<-rnorm(n); m<-.5*x+rnorm(n); y<-.4*m+.2*x+rnorm(n)
  d<-data.frame(revenu=50000+15000*x,motiv=3+.8*m,score=70+10*y)
  e<-data.frame(de=c("revenu","motiv"),vers=c("motiv","score"),stringsAsFactors=FALSE)
  de<-diagnostic_echelles(d); stopifnot(de$probleme, identical(names(de$diviseurs),"revenu"), de$diviseurs[["revenu"]]==1000)
  r<-ajuster_chemins(d,e,names(d)); stopifnot(!isTRUE(r$ok), grepl("Changez l'unit", r$msg), isTRUE(r$echelles$probleme))
  d2<-d; d2$revenu<-d2$revenu/1000; stopifnot(!diagnostic_echelles(d2)$probleme)
  r2<-ajuster_chemins(d2,e,names(d2)); stopifnot(isTRUE(r2$ok))
  # standardises inchanges, b multiplie par 1000
  r3<-lavaan::sem("motiv~revenu\nscore~motiv",data=d2,fixed.x=FALSE,meanstructure=TRUE)
  near(coefs_fleches(r2)$beta, lavaan::standardizedSolution(r3)$est.std[1:2], 1e-6)
})
test("Affichage : decimales selon l'erreur-type et effets ponctuels = bootstrap",{
  stopifnot(identical(dec_se(c(.003,.04,.24,NA)), c(3L,2L,2L,2L)), identical(frd(c(.0131,NA),3), c("0,013","\u2014")))
  sc<-SCENARIOS$reussite; d<-simuler_donnees("reussite",400,2026)
  r<-ajuster_chemins(d,sc$depart,sc$vars$nom)
  ep<-ordonner_effets(effets_ponctuels(r), r$edges); eb<-decomposer_effets(d,sc$depart,B_boot=20,graine=1)
  m<-merge(ep,eb,by=c("cause","effet")); near(m$total.x,m$total.y,1e-10); near(m$indirect.x,m$indirect.y,1e-10)
  stopifnot(ep$a_indirect[1], !ep$a_indirect[nrow(ep)], all(diff(abs(ep$indirect[ep$a_indirect]))<=0))
})
cat("\n",passed,"groupes de tests passes.\n")
print(sessionInfo())
