# Run inside an extracted 2.1 research bundle, not the application folder.
# Verifies accidental-integrity manifest and available selected-model outputs.
 (function(){
  r<-function(file)read.csv(file,stringsAsFactors=FALSE)
  man<-r("manifest_md5.csv")
  stopifnot(all(file.exists(man$path)),identical(unname(tools::md5sum(man$path)),man$md5))
  cat("PASS:",nrow(man),"files match bundle MD5 manifest.\n")
  print(r("export_status.csv"),row.names=FALSE)
  source("app_snapshot/engine.R",local=TRUE)
  source("app_snapshot/engine_v2.R",local=TRUE)
  source("app_snapshot/research_helpers.R",local=TRUE)
  equal<-function(a,b)stopifnot(length(a)==length(b),all(is.finite(a)),all(is.finite(b)),max(abs(a-b))<1e-5)
  meta<-r("scenario.csv")
  x<-r("selected_provider_bands.csv")
  if(file.exists("observed_flows.csv")){
    f<-r("observed_flows.csv");stopifnot(all(f$stops==f$admitted+f$nonadmitted),all(f$residual==f$closing-f$opening-f$new+f$stops))
    val<-function(m,p)x$total[x$month==m & x$part==p]
    for(i in seq_len(nrow(f))){
      m<-f$month[i];opening_m<-format(seq(as.Date(paste0(m,"-01")),by="-1 month",length.out=2)[2],"%Y-%m")
      equal(c(f$opening[i],f$new[i],f$admitted[i],f$nonadmitted[i],f$closing[i]),c(val(opening_m,"incomplete"),val(m,"new"),val(m,"admitted"),val(m,"nonadmitted"),val(m,"incomplete")))
    }
    cat("PASS: observed flow arithmetic and selected data match.\n")
  }
  if(!file.exists("identification_results.csv")){cat("No conditional scenario exported; no model verification performed.\n");return(invisible(NULL))}
  a<-r("opening_cohort.csv"); m<-r("model_inputs.csv"); id<-r("identification_results.csv")
  b<-count_bounds(a$shorter,a$longer,m$new,m$stops,m$other_cap)
  verify_id<-function(name,z){
    row<-id[id$model==name,];stopifnot(nrow(row)==1)
    equal(c(z$theta,z$d),c(row$lo,row$hi,row$dl,row$du))
  }
  verify_id("Monthly prefixes",b)
  verify_id("Terminal totals",count_bounds(a$shorter,a$longer,sum(m$new),sum(m$stops),sum(m$other_cap)))
  cat("PASS: terminal and prefix models.\n")
  check_q<-function(file,z,w,O){
    q<-r(file);g<-query_comparison(z,w)
    stopifnot(all(q$hypothetical_O==O),identical(q$estimand,g$estimand))
    for(n in c("before_lo","before_hi","after_lo","after_hi","gain_pp"))equal(q[[n]],g[[n]])
  }
  if(file.exists("count_information_query.csv")){
    q<-r("count_information_query.csv");O<-q$hypothetical_O[1];stopifnot(O>=b$O[1],O<=b$O[2])
    check_q("count_information_query.csv",b,known_O(a$shorter,a$longer,O),O)
    cat("PASS: count query comparison.\n")
  }
  if("Age eligibility"%in%id$model || file.exists("terminal_stock.csv") || file.exists("age_information_query.csv")){
    stopifnot(requireNamespace("lpSolve",quietly=TRUE))
    bands<-paste0("band_",0:104); months<-c(meta$start,m$month)
    op<-x[x$month==meta$start&x$part=="incomplete",];open<-as.numeric(unlist(op[1,bands],use.names=FALSE))
    cm<-do.call(rbind,lapply(m$month,function(v){
      q<-x[x$month==v&x$part%in%c("admitted","nonadmitted"),];c(colSums(q[,bands,drop=FALSE]),sum(q$unknown))
    }))
    cl<-x[x$month==meta$end&x$part=="incomplete",];closing<-c(as.numeric(unlist(cl[1,bands],use.names=FALSE)),cl$unknown)
    solve<-function(cl=NULL,O=NULL)extended_network(open,cm,m$new,m$other_cap,months,meta$threshold,closing=cl,O=O)
    if("Age eligibility"%in%id$model){verify_id("Age eligibility",age_network(open,cm,m$new,m$other_cap,months,meta$threshold));cat("PASS: clock-age model.\n")}
    if(file.exists("terminal_stock.csv")){
     stock<-r("terminal_stock.csv")
     if(all(is.finite(c(stock$lo,stock$hi)))){z<-solve(closing);equal(c(z$theta,z$d,z$O),c(stock$lo,stock$hi,stock$d_lo,stock$d_hi,stock$O_lo,stock$O_hi));cat("PASS: terminal-stock model.\n")}
    }
    if(file.exists("age_information_query.csv")){
     q<-r("age_information_query.csv");O<-q$hypothetical_O[1];arg<-if(meta$stock_enabled)closing else NULL
     z<-solve(arg);w<-solve(arg,O);check_q("age_information_query.csv",z,w,O)
     cat("PASS: age-informed LP query comparison.\n")
    }
  }
  cat("Finished available selected-scenario checks; this does not validate all monitoring, figures, source data or clinical utility.\n")
})()
