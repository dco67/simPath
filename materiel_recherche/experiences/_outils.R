# Aides partagées, sans modification du moteur simPath.
ouvrir_sortie<-function(nom) {
 out<-file.path(kit,"sorties","experiences",nom)
 dir.create(out,recursive=TRUE,showWarnings=FALSE)
 out
}
valide<-function(fit) inherits(fit,"lavaan") && isTRUE(lavaan::lavInspect(fit,"converged")) &&
 isTRUE(suppressWarnings(lavaan::lavInspect(fit,"post.check")))
sauver<-function(x,nom)write.csv(x,file.path(out,nom),row.names=FALSE,na="")
session<-function()capture.output(sessionInfo(),file=file.path(out,"session-info.txt"))
ajuster<-function(model,d,...)lavaan::sem(model,data=d,fixed.x=FALSE,meanstructure=TRUE,auto.cov.y=FALSE,...)
