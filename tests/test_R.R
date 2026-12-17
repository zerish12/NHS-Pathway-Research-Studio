# Run from app root: Rscript tests/test_R.R
source("engine.R")
stopifnot(requireNamespace("lpSolve",quietly=TRUE))
op<-numeric(105);op[2]<-4;op[21]<-6
cm<-matrix(0,1,106);cm[1,22]<-3;cm[1,3]<-2
z<-age_network(op,cm,10,0,c("2026-08","2026-09"),18)
stopifnot(isTRUE(all.equal(z$theta,c(.5,.5),tolerance=1e-7)),isTRUE(all.equal(z$d,c(0,.5),tolerance=1e-7)))
cm[1,91]<-1;stopifnot(is.null(age_network(op,cm,10,0,c("2026-08","2026-09"),18)$theta))
b<-count_bounds(40,60,0,70,0);stopifnot(isTRUE(all.equal(b$theta,c(.5,1))))
stopifnot(isTRUE(all.equal(known_O(40,60,70)$theta,c(.5,1))))
raw<-read.csv("data/provider_bands.csv",stringsAsFactors=FALSE)
ref<-read.csv("tests/network_results.csv",stringsAsFactors=FALSE)
bands<-paste0("band_",0:104);months<-c("2026-08","2026-09","2026-10")
for(i in seq_len(nrow(ref))){
  r<-ref[i,];x<-raw[raw$provider==r$provider,];op<-x[x$month==months[1]&x$part=="incomplete",]
  o<-as.numeric(unlist(op[1,bands],use.names=FALSE));A<-sapply(months[-1],function(m)x$total[x$month==m&x$part=="new"])
  cm<-do.call(rbind,lapply(months[-1],function(m){q<-x[x$month==m&x$part%in%c("admitted","nonadmitted"),];c(colSums(q[,bands,drop=FALSE]),sum(q$unknown))}))
  B<-rep(floor(sum(o)*r$cap/100),2);z<-age_network(o,cm,A,B,months,18)
  if(tolower(as.character(r$age_feasible))=="true"){
    stopifnot(!is.null(z$theta),max(abs(z$theta-c(r$age_lo,r$age_hi)))<1e-6,max(abs(z$d-c(r$age_diff_lo,r$age_diff_hi)))<1e-6)
  }else stopifnot(is.null(z$theta))
}
cat("PASS: R engine matches independent SciPy reference on",nrow(ref),"real scenarios.\n")
