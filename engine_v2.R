# Terminal-stock extension of the verified V1 transport relaxation.
# Each source capacity can supply clock stops OR terminal open stock, not both.
# Unused sources represent unspecified exits or unused other-source allowance.
# This is NOT a full multi-period stock-transition model.
extended_network <- function(open, completion, A, B, months, k, closing=NULL, O=NULL) {
  stopifnot(length(open)==105,ncol(completion)==106,nrow(completion)==length(A),
            length(B)==length(A),length(months)==length(A)+1,k>=1,k<=104)
  n<-length(A); ends<-month_end(months)
  src<-data.frame(kind=c(rep("opening",105),rep("new",n),rep("extra",n)),
    band=c(0:104,rep(NA_integer_,2*n)),period=c(rep(0,105),seq_len(n),seq_len(n)),cap=c(open,A,B))
  src<-src[src$cap>0,,drop=FALSE]
  dem<-data.frame(period=rep(seq_len(n),each=106),band=rep(0:105,n),
                  count=as.vector(t(completion)),type="stop")
  if(!is.null(closing)) {
    stopifnot(length(closing)==106)
    dem<-rbind(dem,data.frame(period=n,band=0:105,count=closing,type="stock"))
  }
  dem<-dem[dem$count>0,,drop=FALSE]
  S<-sum(open[seq_len(k)]); L<-sum(open[(k+1):105])
  if(S<=0||L<=0)return(list(reason="Both opening groups must be nonempty"))
  if(nrow(dem)==0){if(!is.null(O)&&O!=0)return(list(reason="Nonzero query with no stops"));return(list(theta=c(0,0),d=c(0,0),O=c(0,0),reason=""))}
  if(nrow(src)==0)return(list(reason="No sources"))
  e<-lapply(seq_len(nrow(dem)),function(j){
    t<-dem$period[j]; b<-dem$band[j]; avail<-src$period<=t
    if(b!=105){
      dl<-7*b;du<-if(b==104)Inf else 7*(b+1)
      ix<-which(src$kind=="opening")
      elapsed_max<-as.numeric(ends[t+1]-ends[1])
      elapsed_min<-if(dem$type[j]=="stock")elapsed_max else as.numeric(ends[t]-ends[1])
      sl<-7*src$band[ix]+elapsed_min
      su<-ifelse(src$band[ix]==104,Inf,7*(src$band[ix]+1))+elapsed_max
      avail[ix]<-avail[ix] & sl<=du & su>=dl
      ix<-which(src$kind=="new" & avail)
      if(length(ix))avail[ix]<-as.numeric(ends[t+1]-ends[src$period[ix]])>=dl
      # Other sources have unrestricted ages.
    }
    which(avail)
  })
  if(any(lengths(e)==0))return(list(reason="A stop or stock age band has no eligible source"))
  si<-unlist(e,use.names=FALSE);di<-rep(seq_along(e),lengths(e));ns<-nrow(src);nd<-nrow(dem);ne<-length(si)
  if(as.double(ns+nd)*ne>2e7)return(list(reason="Network size exceeds interactive memory guard; shorten horizon"))
  M<-matrix(0,nrow=ns+nd,ncol=ne)
  M[cbind(si,seq_len(ne))]<-1;M[cbind(ns+di,seq_len(ne))]<-1
  dirs<-c(rep("<=",ns),rep("=",nd));rhs<-c(src$cap,dem$count)
  op<-src$kind[si]=="opening" & dem$type[di]=="stop"
  lg<-as.numeric(op & !is.na(src$band[si]) & src$band[si]>=k)
  sh<-as.numeric(op & !is.na(src$band[si]) & src$band[si]<k)
  opening_obj<-lg+sh
  if(!is.null(O)){
    stopifnot(length(O)==1,is.finite(O),O>=0,O==floor(O))
    M<-rbind(M,opening_obj);dirs<-c(dirs,"=");rhs<-c(rhs,O)
  }
  solve_pair<-function(obj){
    vapply(c("min","max"),function(dir){
      z<-lpSolve::lp(dir,obj,M,dirs,rhs)
      if(z$status!=0)NA_real_ else z$objval
    },numeric(1))
  }
  theta<-solve_pair(lg)/L;d<-solve_pair(lg/L-sh/S)
  if(anyNA(c(theta,d)))return(list(reason="No certified optimum (infeasible or solver failure)"))
  qr<-if(is.null(O))solve_pair(opening_obj) else c(O,O)
  if(anyNA(qr))return(list(reason="Opening-query range optimisation failed"))
  list(theta=unname(pmin(1,pmax(0,theta))),d=unname(pmin(1,pmax(-1,d))),
       O=unname(qr),edges=ne,reason="",outer=!is.null(O))
}
