fa<-grep("^--file=",commandArgs(),value=TRUE)
kit<-if(length(fa))dirname(normalizePath(sub("^--file=","",fa[1])))else normalizePath(".")
Sys.setenv(SIMPATH_KIT_ROOT=kit)
files<-list.files(file.path(kit,"experiences"),pattern="^[0-9].*\\.R$",full.names=TRUE)
for(f in files) { cat("\nExécution :",basename(f),"\n");sys.source(f,envir=new.env(parent=globalenv()),chdir=TRUE) }
cat("\nSix expériences terminées. Examiner les résultats et sessions dans sorties/.\n")
