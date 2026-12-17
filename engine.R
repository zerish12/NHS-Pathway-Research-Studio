# Conditional identification, not a clinical decision system.
count_bounds <- function(S,L,A,C,B=rep(0,length(A))) {
  stopifnot(S>0,L>0,length(A)>0,length(A)==length(C),length(B)==length(A),
    all(is.finite(c(S,L,A,C,B))),all(c(S,L,A,C,B)>=0),all(c(S,L,A,C,B)==floor(c(S,L,A,C,B))))
  cc <- cumsum(C); ca <- cumsum(A+B)
  if(any(cc>S+L+ca)) return(NULL)
  loL <- max(0,cc-S-ca); hiL <- min(L,sum(C))
  loS <- max(0,cc-L-ca); hiS <- min(S,sum(C))
  list(theta=c(loL,hiL)/L,d=c(loL/L-hiS/S,hiL/L-loS/S),
       O=c(max(0,cc-ca),min(S+L,sum(C))))
}
known_O <- function(S,L,O) {
  lo<-max(0,O-S); hi<-min(L,O)
  list(theta=c(lo,hi)/L,d=c(lo/L-(O-lo)/S,hi/L-(O-hi)/S))
}
decision <- function(d,delta) {
  if(any(!is.finite(d))) return("Unavailable")
  if(d[2]< -delta) "Lower longer-wait completion rate"
  else if(d[1]>delta) "Higher longer-wait completion rate"
  else "Inconclusive"
}
month_end <- function(x) {
  as.Date(vapply(x,function(m) as.character(seq(as.Date(paste0(m,"-01")),by="month",length.out=2)[2]-1),character(1)))
}
# Bipartite transportation relaxation: conservative closed age envelopes,
# no forced utilisation of sources, no closing-stock constraints.
age_network <- function(open, completion, A, B, months, k) {
  stopifnot(length(open)==105,ncol(completion)==106,nrow(completion)==length(A),length(B)==length(A),length(months)==length(A)+1)
  n<-length(A); ends<-month_end(months)
  sources<-data.frame(kind=c(rep("opening",105),rep("new",n),rep("extra",n)),
    band=c(0:104,rep(NA_integer_,2*n)),period=c(rep(0,105),seq_len(n),seq_len(n)),cap=c(open,A,B))
  sources<-sources[sources$cap>0,,drop=FALSE]; rownames(sources)<-NULL
  demands<-data.frame(period=rep(seq_len(n),each=106),band=rep(c(0:104,105),n),count=as.vector(t(completion)))
  demands<-demands[demands$count>0,,drop=FALSE];rownames(demands)<-NULL
  S<-sum(open[seq_len(k)]);L<-sum(open[(k+1):105])
  if(nrow(demands)==0) return(list(theta=c(0,0),d=c(0,0),edges=0,reason=""))
  if(nrow(sources)==0) return(list(reason="No eligible sources"))
  e<-lapply(seq_len(nrow(demands)),function(j){
    t<-demands$period[j]; b<-demands$band[j]
    avail<-sources$period<=t
    if(b!=105){
      dl<-7*b;du<-if(b==104) Inf else 7*(b+1)
      isop<-sources$kind=="opening"; isn<-sources$kind=="new"
      ix<-which(isop)
      sl<-7*sources$band[ix]+as.numeric(ends[t]-ends[1])
      su<-ifelse(sources$band[ix]==104,Inf,7*(sources$band[ix]+1))+as.numeric(ends[t+1]-ends[1])
      avail[ix]<-avail[ix] & sl<=du & su>=dl
      ix<-which(isn & avail)
      if(length(ix)) avail[ix]<-as.numeric(ends[t+1]-ends[sources$period[ix]])>=dl
    }
    which(avail)
  })
  if(any(lengths(e)==0)) return(list(reason="At least one completion band has no eligible source"))
  si<-unlist(e,use.names=FALSE);di<-rep(seq_along(e),lengths(e))
  ns<-nrow(sources);nd<-nrow(demands);ne<-length(si)
  # Two nonzero entries per edge; transport polytope integral for integer counts.
  M<-matrix(0,nrow=ns+nd,ncol=ne)
  M[cbind(si,seq_len(ne))]<-1;M[cbind(ns+di,seq_len(ne))]<-1
  dirs<-c(rep("<=",ns),rep("=",nd));rhs<-c(sources$cap,demands$count)
  op<-sources$kind[si]=="opening"; lg<-op & !is.na(sources$band[si]) & sources$band[si]>=k
  sh<-op & !is.na(sources$band[si]) & sources$band[si]<k
  solve_one<-function(obj,dir){
    z<-lpSolve::lp(dir,obj,M,dirs,rhs)
    if(z$status!=0) return(NA_real_)
    z$objval
  }
  theta<-c(solve_one(as.numeric(lg),"min"),solve_one(as.numeric(lg),"max"))/L
  d<-c(solve_one(lg/L-sh/S,"min"),solve_one(lg/L-sh/S,"max"))
  if(anyNA(c(theta,d))) return(list(reason="Optimiser did not return an optimum (infeasible or solver failure)"))
  list(theta=pmin(1,pmax(0,theta)),d=pmin(1,pmax(-1,d)),edges=ne,reason="")
}
