# Presentation and reproducibility helpers; statistical engines are unchanged.
version_label <- "2.1"
bridge_levels <- c("Opening","New periods","Clock stops","Net residual","Closing")
bridge_frame <- function(f) {
  stopifnot(nrow(f)==1, all(is.finite(unlist(f[c("opening","new","stops","residual","closing")]))))
  value <- c(f$opening,f$new,-f$stops,f$residual,f$closing)
  stopifnot(sum(value[1:4])==value[5])
  ends <- c(cumsum(value[1:4]),value[5])
  starts <- c(0,ends[1:3],0)
  data.frame(stage=factor(bridge_levels,levels=bridge_levels),value=value,
             start=starts,end=ends,kind=c("Stock","Inflow","Outflow","Residual","Stock"))
}
query_comparison <- function(before,after) {
  stopifnot(length(before$theta)==2,length(after$theta)==2,length(before$d)==2,length(after$d)==2)
  d <- data.frame(estimand=c("Longer-wait stop proportion (%)","Longer minus shorter rate (pp)"),
    before_lo=c(before$theta[1],before$d[1]),before_hi=c(before$theta[2],before$d[2]),
    after_lo=c(after$theta[1],after$d[1]),after_hi=c(after$theta[2],after$d[2]))
  d$before_width <- d$before_hi-d$before_lo
  d$after_width <- d$after_hi-d$after_lo
  d$gain_pp <- 100*(d$before_width-d$after_width)
  # Only round floating-point noise, never hide a substantive widening.
  d$gain_pp[abs(d$gain_pp)<1e-7] <- 0
  d$relative_gain_percent <- ifelse(d$before_width>1e-10, d$gain_pp/d$before_width,NA_real_)
  d
}
