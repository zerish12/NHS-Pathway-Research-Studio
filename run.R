needed<-c("shiny","ggplot2","plotly","lpSolve","scales","zip")
missing<-needed[!vapply(needed,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing))stop("Install required packages first: install.packages(c(",paste(shQuote(missing),collapse=", "),"))")
shiny::runApp(".",launch.browser=TRUE)
