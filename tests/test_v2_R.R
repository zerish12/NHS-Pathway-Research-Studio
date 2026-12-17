# Run from the V2 app folder after installing lpSolve.
source("engine.R")
source("engine_v2.R")
stopifnot(requireNamespace("lpSolve",quietly=TRUE))
op<-numeric(105);op[2]<-4;op[4]<-6
cm<-matrix(0,1,106);cm[1,4]<-4;cl<-numeric(106);cl[8]<-6
m<-c("2026-08","2026-09")
a<-extended_network(op,cm,0,0,m,2)
b<-extended_network(op,cm,0,0,m,2,closing=cl)
stopifnot(max(abs(a$theta-c(0,4/6)))<1e-7,max(abs(b$theta))<1e-7,max(abs(b$O-c(4,4)))<1e-7)
raw<-read.csv("data/provider_bands.csv",stringsAsFactors=FALSE);ref<-read.csv("tests/v2_reference.csv",stringsAsFactors=FALSE)
bands<-paste0("band_",0:104);m<-c("2026-08","2026-09","2026-10")
for(i in seq_len(nrow(ref))){
 r<-ref[i,];x<-raw[raw$provider==r$provider,]
 op<-x[x$month==m[1]&x$part=="incomplete",];o<-as.numeric(unlist(op[1,bands],use.names=FALSE))
 a<-sapply(m[-1],function(v)x$total[x$month==v&x$part=="new"])
 cm<-do.call(rbind,lapply(m[-1],function(v){q<-x[x$month==v&x$part%in%c("admitted","nonadmitted"),];c(colSums(q[,bands,drop=FALSE]),sum(q$unknown))}))
 q<-x[x$month==m[3]&x$part=="incomplete",];cl<-if(r$model=="stock")c(as.numeric(unlist(q[1,bands],use.names=FALSE)),q$unknown) else NULL
 B<-rep(floor(sum(o)*r$cap/100),length(a));z<-extended_network(o,cm,a,B,m,18,cl)
 if(tolower(as.character(r$feasible))=="true"){
  stopifnot(!is.null(z$theta),max(abs(c(z$theta,z$d,z$O)-c(r$lo,r$hi,r$dlo,r$dhi,r$Olo,r$Ohi)))<1e-5)
  w<-extended_network(o,cm,a,B,m,18,cl,O=r$query)
  stopifnot(!is.null(w$theta),max(abs(c(w$theta,w$d)-c(r$qlo,r$qhi,r$qdlo,r$qdhi)))<1e-5)
 }else stopifnot(is.null(z$theta))
}
cat("PASS: V2 R engine matches independent SciPy reference on",nrow(ref),"real model/cap scenarios and conditional queries.\n")
