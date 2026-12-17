library(shiny)
library(ggplot2)
library(plotly)
source("engine.R",local=TRUE)
source("engine_v2.R",local=TRUE)
source("research_helpers.R",local=TRUE)
raw<-read.csv("data/provider_bands.csv",check.names=FALSE,stringsAsFactors=FALSE)
months<-sort(unique(raw$month))
providers<-unique(raw[raw$part=="incomplete",c("provider","name")])
providers<-providers[!duplicated(providers$provider),];providers<-providers[order(providers$name),]
choices<-setNames(providers$provider,paste(providers$name,providers$provider,sep=" | "))
bands<-paste0("band_",0:104)
navy<-"#183852";teal<-"#007e83";orange<-"#df913a";blue<-"#4778b7";purple<-"#8b69bf";red<-"#c24c58"
fmt<-function(x) ifelse(is.na(x),"Missing",format(round(x),big.mark=",",scientific=FALSE,trim=TRUE))
pct<-function(x) sprintf("%.1f%%",100*x)
pp<-function(x) sprintf("%.1f pp",100*x)
interval<-function(x,fun=pct) paste(fun(x),collapse=" to ")
number_axis<-function(x) format(x,big.mark=",",scientific=FALSE,trim=TRUE)
theme_set(theme_minimal(base_size=13)+theme(
  text=element_text(colour=navy),plot.title=element_text(face="bold",size=16),
  plot.subtitle=element_text(colour="#60788a"),panel.grid.minor=element_blank(),
  panel.grid.major.x=element_blank(),legend.position="bottom",axis.title=element_text(size=11),
  plot.margin=margin(12,16,10,10)))
interactive_plot<-function(p) {
  z<-ggplotly(p,tooltip=c("x","y","colour","fill","text"))
  z<-plotly::layout(z,legend=list(orientation="h",x=0,y=-0.34),margin=list(b=115,t=50,l=76,r=24),font=list(size=12))
  config(z,displaylogo=FALSE,toImageButtonOptions=list(format="png",scale=3),modeBarButtonsToRemove=c("lasso2d","select2d"))
}
panel<-function(title,...){div(class="panelbox",h3(title),...)}
insight<-function(...) div(class="insight",...)
kpi<-function(label,value,foot) div(class="kpi",div(class="kpilabel",label),div(class="kpivalue",value),div(class="kpifoot",foot))
ui<-fluidPage(tags$head(tags$title("NHS Pathway Research Studio 2.1"),tags$link(rel="stylesheet",href="style.css")),
 div(class="hero",div(h1("NHS Pathway Research Studio 2.1"),p("Can aggregate waiting-list data reveal how the original longer-waiting cohort is progressing — or is the evidence fundamentally inconclusive?")),
 div(class="tag","Independent research • RTT reproducible research • V2.1")),
 sidebarLayout(sidebarPanel(width=3,
   h4("Research controls"),
   selectInput("provider","NHS provider",choices=choices,selected=if("R1H"%in%providers$provider)"R1H" else providers$provider[1]),
   sliderInput("threshold","Opening long-wait cut-off (weeks)",min=1,max=104,value=18,step=1,ticks=FALSE),
   selectInput("start","Opening snapshot",choices=months[-length(months)],selected=if("2026-08"%in%months)"2026-08" else months[1]),
   selectInput("end","End of observation",choices=months[-1],selected=tail(months,1)),
   tags$hr(),h4("Identification assumptions"),
   checkboxInput("assume","Enable conditional cohort analysis",FALSE),
   sliderInput("cap","Other-source cap per month (% of opening stock)",min=0,max=100,value=10,step=1,post="%"),
   sliderInput("stress","Stress-test maximum cap (%)",min=0,max=100,value=30,step=1,post="%"),
   checkboxInput("age","Test additional clock-age eligibility model",TRUE),
   sliderInput("delta","Decision margin (percentage points)",0,50,5,step=1),
   p(class="muted","Caps are scenarios, not estimated transfers. Age eligibility assumes comparable clocks without resets for opening paths and genuine new starts."),
   actionButton("reset","Reset research controls"),tags$hr(),
   downloadButton("export","Export research bundle (ZIP)"),
   p(class="muted","Frozen official monthly releases. Pathways, not distinct people. No NHS endorsement.")),
 mainPanel(width=9,
  tabsetPanel(id="tab",
   tabPanel("Overview",uiOutput("summary"),
     panel("Waiting-list trajectory",p(class="muted","Observed stocks only. Select a different provider or age cut-off to explore."),plotlyOutput("trajectory",height="330px"),uiOutput("observed_text")),
     fluidRow(column(7,panel("Waiting-time distribution",plotlyOutput("age_hist",height="390px"))),
       column(5,panel("Age composition over time",plotlyOutput("composition",height="390px")))),
     panel("Published monthly stock",tableOutput("stocks"))),
   tabPanel("Flow audit",
     panel("Where does the stock–flow identity break?",p("Closing stock − opening stock − new periods + all reported clock stops."),plotlyOutput("flowchart",height="375px"),uiOutput("audit_text"),tableOutput("flow_table")),
     panel("Observed stock-flow bridge",plotlyOutput("bridge",height="420px"),downloadButton("bridge_png","PNG • 600 dpi"),downloadButton("bridge_pdf","Vector PDF"),p(class="muted","Latest selected month. Accounting bridge, not a linked pathway history.")),
     panel("Provider comparison | latest selected month",
       sliderInput("min_stock","Minimum peer opening stock",0,10000,100,step=100),
       checkboxInput("full_scale","Display full raw percentage scale (extremes may compress the plot)",FALSE),
       uiOutput("peer_summary"),plotlyOutput("peer",height="380px"),plotlyOutput("peer_scatter",height="400px"),
       h4("Extreme observations among included peers"),tableOutput("extremes"),
       p(class="muted","Filter and scale are explicit; not a performance ranking. Extreme percentages can arise from very small denominators."))),
   tabPanel("Identification lab",
     panel("Opening cohort: what can the aggregates identify?",uiOutput("ident_kpi"),plotlyOutput("intervals",height="320px"),uiOutput("interpret"),
       downloadButton("fig","PNG • 600 dpi"),downloadButton("figpdf","Vector PDF")),
     fluidRow(column(6,panel("Evidence over successive horizons",plotlyOutput("horizons",height="340px"),p(class="muted","Different horizons are different outcomes; interval widths need not decrease."))),
       column(6,panel("Same-horizon information gain",plotlyOutput("widths",height="340px"),p(class="muted","Compares terminal totals, prefix totals and optional age information for the same outcome.")))),
     panel("Constraint audit",tableOutput("constraints"))),
   tabPanel("Robust decisions",
     panel("Sensitivity to unobserved sources",plotlyOutput("sensitivity",height="390px"),uiOutput("robust_text"),
     p(class="muted","Count-only sensitivity envelope; nested cap sets. No probability, confidence interval or calibrated sequential alarm.")),
     panel("Age-model stress test",checkboxInput("age_stress","Run age-constrained optimisation at five benchmark caps and the selected cap",FALSE),conditionalPanel("input.age_stress == true && input.age == true && input.assume == true",plotlyOutput("age_sensitivity",height="340px"),uiOutput("age_stress_note"))),
     panel("Three-way decision map",plotlyOutput("decisionmap",height="330px"),
     p("Lower or higher rate requires the entire identified difference interval beyond the selected margin. Everything else is inconclusive. This is an analytical classification, not clinical advice."))),
   tabPanel("Value of information",
     panel("Would one extra aggregate resolve ambiguity?",p("Hypothetical query: how many reported clock stops came from pathways already open at the beginning of the selected horizon?"),
       sliderInput("query","Position of hypothetical answer within its feasible range (%)",0,100,50,step=1,post="%"),
       uiOutput("query_summary"),plotlyOutput("voi",height="340px"),tableOutput("count_query_compare"),plotlyOutput("voi_curve",height="320px"),uiOutput("voi_text"),downloadButton("count_png","PNG • 600 dpi"),downloadButton("count_pdf","Vector PDF"))),
   tabPanel("Stock & information",
     panel("Advanced age-and-stock relaxation",
       p("Compare clock-stop age eligibility with an additional terminal-stock requirement. Unused source capacity remains allowed; intermediate closing stocks are NOT constrained."),
       checkboxInput("stock_model","Run terminal-stock optimisation (maximum six months)",FALSE),
       conditionalPanel("input.stock_model == true",uiOutput("stock_model_text"),plotlyOutput("stock_intervals",height="335px"))),
     panel("Age-informed information acquisition",
       p("Hypothetical exact count of clock stops from the original opening cohort. Uses the terminal-stock model when enabled; otherwise uses age eligibility alone."),
       checkboxInput("age_query","Enable age-informed query experiment (maximum six months)",FALSE),
       conditionalPanel("input.age_query == true",sliderInput("age_query_position","Hypothetical answer within feasible opening-stop range (%)",0,100,50,step=1),uiOutput("age_query_text"),plotlyOutput("age_query_plot",height="360px"),tableOutput("age_query_compare"),uiOutput("age_query_interpretation"),downloadButton("age_png","PNG • 600 dpi"),downloadButton("age_pdf","Vector PDF")),
       p(class="muted","The added equality is solved as a continuous relaxation. Conditional intervals are conservative outer bounds for integer histories; not certified integer-sharp."))),
   tabPanel("Longitudinal monitoring",
     panel("Rolling opening-cohort identification",
       p("Each point is a different opening cohort and one-month clock-stop horizon. This is descriptive uncertainty monitoring, not a calibrated sequential alarm."),
       uiOutput("monitor_summary"),plotlyOutput("monitor_plot",height="450px"),h4("Identification width by monthly horizon"),plotlyOutput("monitor_width",height="300px"),downloadButton("monitor_png","PNG • 600 dpi"),downloadButton("monitor_pdf","Vector PDF"),tableOutput("monitor_table"),
       p(class="muted","Missing months and unknown opening ages are excluded explicitly. Other-source cap is applied to each month's own opening stock; provider-code continuity is not independently verified."))),
   tabPanel("Research methods",
     panel("Guided research experiment", p("Reproduce the Barts Health example and compare information gain under two declared other-source caps. The settings are hypothetical, not estimated transfers."), actionButton("preset10","Barts • 10% cap"), actionButton("preset5","Barts • 5% cap"), p(class="muted","Both presets enable conditional analysis, clock-age eligibility, terminal stock and the hypothetical midpoint query. Compare the two estimands in Stock & information.")),
     panel("Scientific estimand and model",tags$ol(
        tags$li("Compare the cumulative clock-stop proportions of longer- and shorter-waiting pathways in the same opening cohort. Clock stops include non-treatment outcomes."),
        tags$li("Count relaxation uses published new periods and declared capacities of other sources, with prefix feasibility and one stop per distinct opening pathway."),
        tags$li("Optional age model uses a bipartite transportation network: opening weekly age-band supplies, monthly new/other source capacities, and observed clock-stop age-band demands. Calendar-day envelopes allow possible ages, including the open-ended tail and unknown stop ages."),
        tags$li("Opening age unknown: conditional analysis is withheld rather than silently imputing. Closing stocks are audited; the optional extension additionally imposes the terminal age distribution."),
        tags$li("Transportation constraints have an integer flow structure. Extrema apply to this explicitly relaxed network; they are not demonstrated sharp bounds for all NHS histories."),
        tags$li("Value of information uses exact count-model bounds conditional on a hypothetical known opening-cohort stop total. No probability distribution or financial cost assumed."))),
     panel("Assumptions and research limits",p("No individual linkage, case mix, patient outcomes, clinical priority or causal inference. Nonzero residuals cannot identify gross transfers. Age eligibility assumes comparable unchanged clocks; it may conflict with real administrative events. The optional extension constrains terminal stock but not all intermediate stocks; no validated gross-transfer cap or sequential false-alarm calibration. Research novelty and external validity remain to be established.")),
     panel("Reproducibility",tags$a(href="https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2026-27/",target="_blank","Official NHS England RTT data 2026–27"),tags$br(),tags$a(href="https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2025-26/",target="_blank","Official NHS England RTT data 2025–26"),tags$br(),p("Workbook cross-checks below refer only to the original Aug–Oct 2026 pilot; all 19 extract months passed structural checks."),
       tags$a(href="https://www.england.nhs.uk/wp-content/uploads/sites/2/2025/02/Recording-and-reporting-RTT-waiting-times-guidance-v5.0-Feb25.pdf",target="_blank","RTT recording and reporting guidance"),tableOutput("cross"),tableOutput("audit"),p("See bundled README, source URLs, extraction checks and validation scripts.")))
  )
 )),
 tags$footer("Dr Muhammad Zahir Khan • Independent statistical research • Research prototype, not for operational or clinical decisions"))
server<-function(input,output,session){
 observeEvent(input$reset,{
  updateSelectInput(session,"provider",selected=if("R1H"%in%providers$provider)"R1H" else providers$provider[1])
  updateSliderInput(session,"threshold",value=18);updateSelectInput(session,"start",selected=if("2026-08"%in%months)"2026-08" else months[1]);updateSelectInput(session,"end",selected=tail(months,1))
  updateCheckboxInput(session,"assume",value=FALSE);updateSliderInput(session,"cap",value=10);updateSliderInput(session,"stress",value=30)
  updateCheckboxInput(session,"age",value=TRUE);updateCheckboxInput(session,"stock_model",value=FALSE);updateCheckboxInput(session,"age_query",value=FALSE);updateCheckboxInput(session,"age_stress",value=FALSE);updateSliderInput(session,"delta",value=5);updateSliderInput(session,"query",value=50);updateSliderInput(session,"age_query_position",value=50);updateSliderInput(session,"min_stock",value=100);updateCheckboxInput(session,"full_scale",value=FALSE)
 })
 apply_preset<-function(cap){
  updateSelectInput(session,"provider",selected="R1H");updateSliderInput(session,"threshold",value=18);updateSelectInput(session,"start",selected="2026-08");updateSelectInput(session,"end",selected="2026-10")
  updateCheckboxInput(session,"assume",value=TRUE);updateCheckboxInput(session,"age",value=TRUE);updateCheckboxInput(session,"stock_model",value=TRUE);updateCheckboxInput(session,"age_query",value=TRUE);updateCheckboxInput(session,"age_stress",value=FALSE)
  updateSliderInput(session,"cap",value=cap);updateSliderInput(session,"stress",value=30);updateSliderInput(session,"delta",value=5);updateSliderInput(session,"query",value=50);updateSliderInput(session,"age_query_position",value=50);updateTabsetPanel(session,"tab",selected="Stock & information")
 }
 observeEvent(input$preset10,apply_preset(10));observeEvent(input$preset5,apply_preset(5))
 selected<-reactive(raw[raw$provider==input$provider,,drop=FALSE])
 win<-reactive({validate(need(input$start<input$end,"Choose an end month after the opening month."));months[months>=input$start & months<=input$end]})
 stock<-reactive({
  x<-selected();x<-x[x$part=="incomplete",];x<-x[order(x$month),]
  x$long<-rowSums(x[,bands[(input$threshold+1):105],drop=FALSE])
  x$short<-x$total-x$unknown-x$long
  x[,c("month","total","short","long","unknown")]
 })
 val<-function(x,m,p){q<-x$total[x$month==m & x$part==p];if(length(q)==1)q else NA_real_}
 flow<-reactive({
  x<-selected();w<-win()
  do.call(rbind,lapply(seq_len(length(w)-1),function(i){
   m<-w[i+1];n<-val(x,w[i],"incomplete");z<-val(x,m,"incomplete");a<-val(x,m,"new");u<-val(x,m,"admitted");v<-val(x,m,"nonadmitted")
   data.frame(month=m,opening=n,new=a,admitted=u,nonadmitted=v,stops=u+v,closing=z,residual=z-n-a+u+v)
  }))
 })
 output$summary<-renderUI({
  s<-stock();x<-s[s$month==input$end,];validate(need(nrow(x)==1,"No closing stock record for selected provider."))
  f<-flow();last<-tail(f,1)
  div(class="metricgrid",kpi("Closing pathways",fmt(x$total),input$end),
  kpi(paste0("Over ",input$threshold," weeks (band cut)"),fmt(x$long),"Known age bands"),
  kpi("Longer-wait share",if(x$total>0)pct(x$long/x$total) else "N/A","All reported open pathways"),
  kpi("Net flow residual",fmt(last$residual),"Last selected month"))
 })
 output$trajectory<-renderPlotly({
  s<-stock();validate(need(nrow(s)>0,"No stock rows."))
  d<-rbind(data.frame(month=s$month,value=s$total,series="All pathways"),data.frame(month=s$month,value=s$long,series="Longer waits"))
  interactive_plot(ggplot(d,aes(month,value,colour=series,group=series))+geom_line(linewidth=1.25)+geom_point(size=3.3)+scale_colour_manual(values=c("All pathways"=blue,"Longer waits"=orange))+scale_y_continuous(labels=number_axis,limits=c(0,NA))+labs(x=NULL,y="Open pathways",colour=NULL)+theme(axis.text.x=element_text(angle=35,hjust=1)))
 })
 output$observed_text<-renderUI({
  s<-stock();a<-s[s$month==input$start,];b<-s[s$month==input$end,]
  validate(need(nrow(a)==1 && nrow(b)==1,"No comparable opening and closing stock."))
  insight(strong("Observed interpretation: "),paste("The list changed by",fmt(b$total-a$total),"pathways, while longer-wait stock changed by",fmt(b$long-a$long),"under the selected band cut.")," These changes cannot reveal how many originally longer-waiting pathways stopped their clocks.")
 })
 output$age_hist<-renderPlotly({
  x<-selected();x<-x[x$part=="incomplete" & x$month==input$end,];validate(need(nrow(x)==1,"Missing age profile."))
  d<-data.frame(week=0:104,count=as.numeric(unlist(x[1,bands],use.names=FALSE)),group=ifelse(0:104>=input$threshold,"Longer","Shorter"))
  interactive_plot(ggplot(d,aes(week,count,fill=group))+geom_col(width=.96)+geom_vline(xintercept=input$threshold-.5,linetype=2,colour=navy)+scale_fill_manual(values=c(Longer=orange,Shorter=teal))+scale_y_continuous(labels=number_axis)+labs(x="Published week band (104 = open tail)",y="Pathways",fill=NULL,subtitle=paste("Unallocated ages:",fmt(x$unknown))))
 })
 output$composition<-renderPlotly({
  s<-stock();d<-do.call(rbind,lapply(c("short","long","unknown"),function(n)data.frame(month=s$month,value=s[[n]],group=n)))
  interactive_plot(ggplot(d,aes(month,value,fill=group))+geom_col(position="fill",width=.63)+scale_fill_manual(values=c(short=teal,long=orange,unknown="#9aabbb"),labels=c(long="Longer",short="Shorter",unknown="Unallocated"))+scale_x_discrete(breaks=unique(s$month)[seq(1,nrow(s),by=3)])+scale_y_continuous(labels=scales::label_percent())+labs(x=NULL,y="Share of stock",fill=NULL)+theme(axis.text.x=element_text(angle=45,hjust=1)))
 })
 output$stocks<-renderTable(stock(),digits=0,striped=TRUE)
 output$flowchart<-renderPlotly({
  f<-flow();validate(need(!anyNA(f),"Missing flow fields: no imputation."))
  d<-rbind(data.frame(month=f$month,series="New periods",value=f$new),data.frame(month=f$month,series="Clock stops",value=-f$stops),data.frame(month=f$month,series="Residual",value=f$residual))
  interactive_plot(ggplot(d,aes(month,value,fill=series))+geom_col(position="dodge",width=.7)+geom_hline(yintercept=0)+scale_fill_manual(values=c("New periods"=teal,"Clock stops"=blue,"Residual"=orange))+scale_y_continuous(labels=number_axis)+labs(x=NULL,y="Signed pathway count",fill=NULL))
 })
 output$audit_text<-renderUI({
  f<-flow();validate(need(!anyNA(f),"Incomplete records."))
  div(class="caution",strong("Audit: "),if(any(f$residual!=0))"At least one stock–flow identity is not exact. This does not identify transfers, errors or hidden deterioration. Do not substitute the net residual for an other-source upper bound." else "Net identities reconcile; compensating gross adjustments may still be present.")
 })
 output$flow_table<-renderTable(flow(),digits=0,striped=TRUE)
 peer_data<-reactive({
  a<-read.csv("data/flow_audit.csv");a<-a[a$month==input$end & a$opening>0,];a$rate<-100*a$residual/a$opening
  a
 })
 peer_included<-reactive({a<-peer_data();a[a$opening>=input$min_stock,]})
 output$peer_summary<-renderUI({
  a<-peer_data();d<-peer_included();me<-a[a$provider==input$provider,]
  validate(need(nrow(d)>0,"No peers meet minimum opening stock."))
  div(class="metricgrid",kpi("Included",fmt(nrow(d)),paste("Excluded:",nrow(a)-nrow(d))),
   kpi("Median residual rate",sprintf("%.2f%%",median(d$rate)),"Included peers"),
   kpi("Interquartile range",sprintf("%.2f pp",IQR(d$rate)),"Included peers"),
   kpi("Selected residual rate",if(nrow(me)==1)sprintf("%.2f%%",me$rate) else "Missing",if(nrow(me)==1 && me$opening<input$min_stock)"Selected provider excluded from peers" else "Selected provider"))
 })
 output$peer<-renderPlotly({
  a<-peer_included();validate(need(nrow(a)>0,"No included peers."));m<-peer_data();me<-m[m$provider==input$provider,]
  tx<-if(isTRUE(input$full_scale))identity else asinh
  a$x<-tx(a$rate)
  label<-if(isTRUE(input$full_scale))"Residual / opening stock (%)" else "Residual rate (asinh transform; ticks show original %)"
  p<-ggplot(a,aes(x))+geom_histogram(bins=40,fill=blue,colour="white")+labs(x=label,y="Providers")
  if(!isTRUE(input$full_scale)){br<-c(-10000,-1000,-100,-10,-1,0,1,10,100,1000,10000);p<-p+scale_x_continuous(breaks=asinh(br),labels=br)}
  if(nrow(me)==1)p<-p+geom_vline(xintercept=tx(me$rate),colour=orange,linewidth=1.3)
  interactive_plot(p)
 })
 output$peer_scatter<-renderPlotly({
  a<-peer_included();validate(need(nrow(a)>0,"No included peers."))
  a$selected<-ifelse(a$provider==input$provider,"Selected","Other")
  a$y<-asinh(a$rate);a$hover<-paste(a$name,"|",a$provider,"| residual",sprintf("%.2f%%",a$rate))
  br<-c(-10000,-1000,-100,-10,-1,0,1,10,100,1000,10000)
  interactive_plot(ggplot(a,aes(opening,y,colour=selected, text=hover))+geom_point(alpha=.7,size=2.4)+geom_hline(yintercept=0)+scale_x_log10(labels=number_axis)+scale_y_continuous(breaks=asinh(br),labels=br)+scale_colour_manual(values=c(Selected=orange,Other=blue))+labs(x="Opening pathways (log scale)",y="Residual rate (%) on asinh scale",colour=NULL))
 })
 output$extremes<-renderTable({
  a<-peer_included();a<-a[order(-abs(a$rate)),];head(a[,c("provider","name","opening","residual","rate")],10)
 },digits=2)
 bridge_plot<-reactive({
  f<-tail(flow(),1);validate(need(!anyNA(f),"Missing counts."))
  d<-bridge_frame(f);d$i<-seq_len(nrow(d))
  d$label<-ifelse(d$kind=="Stock",fmt(d$value),paste0(ifelse(d$value>0,"+",""),fmt(d$value)))
  ggplot(d)+geom_rect(aes(xmin=i-.34,xmax=i+.34,ymin=pmin(start,end),ymax=pmax(start,end),fill=kind))+
   geom_segment(data=d[-nrow(d),],aes(x=i+.34,xend=i+1-.34,y=end,yend=end),colour="#7891a1",linetype=2)+
   geom_text(aes(x=i,y=pmax(start,end),label=label),vjust=-.5,size=3.5,colour=navy)+
   scale_x_continuous(breaks=1:5,labels=bridge_levels)+scale_y_continuous(labels=number_axis,expand=expansion(mult=c(.02,.15)))+
   scale_fill_manual(values=c(Stock=blue,Inflow=teal,Outflow=orange,Residual=purple))+
   labs(x=NULL,y="Pathways",subtitle=paste(input$provider,f$month),fill=NULL)+theme(legend.position="none")
 })
 output$bridge<-renderPlotly(interactive_plot(bridge_plot()))
 model_data<-reactive({
  validate(need(isTRUE(input$assume),"Enable conditional cohort analysis in Research controls to explore this model."))
  f<-flow();s<-stock();s<-s[s$month==input$start,]
  validate(need(nrow(s)==1 && !anyNA(f),"Required published records missing."),
    need(s$unknown==0,"Unallocated opening age counts: two-group model withheld."),need(s$short>0 && s$long>0,"Both opening age groups must be nonempty."))
  x<-selected();op<-x[x$part=="incomplete" & x$month==input$start,]
  cm<-do.call(rbind,lapply(f$month,function(m){
    q<-x[x$month==m & x$part %in% c("admitted","nonadmitted"),]
    c(colSums(q[,bands,drop=FALSE]),sum(q$unknown))
  }))
  validate(need(all(rowSums(cm)==f$stops),"Stop age data do not reconcile with published totals."))
  list(S=s$short,L=s$long,A=f$new,C=f$stops,open=as.numeric(unlist(op[1,bands],use.names=FALSE)),cm=cm,months=win(),N=s$total)
 })
 caps<-function(m,cap) rep(floor(m$N*cap/100),length(m$A))
 result<-reactive({
  m<-model_data();B<-caps(m,input$cap);b<-count_bounds(m$S,m$L,m$A,m$C,B)
  validate(need(!is.null(b),"Infeasible count model under declared source caps. Enlarge the scenario cap or change the provider."))
  terminal<-count_bounds(m$S,m$L,sum(m$A),sum(m$C),sum(B))
  age<-NULL
  if(isTRUE(input$age)) age<-if(length(m$A)<=6) age_network(m$open,m$cm,m$A,B,m$months,input$threshold) else list(reason="Choose a horizon of at most six months for age optimisation")
  list(m=m,B=B,b=b,terminal=terminal,age=age)
 })
 frames<-reactive({
  r<-result(); rows<-list(r$terminal,r$b); names<-c("Terminal totals","Monthly prefixes")
  if(!is.null(r$age) && !is.null(r$age$theta)){rows<-c(rows,list(r$age));names<-c(names,"Age eligibility")}
  d<-do.call(rbind,lapply(seq_along(rows),function(i) data.frame(model=names[i],lo=rows[[i]]$theta[1],hi=rows[[i]]$theta[2],dl=rows[[i]]$d[1],du=rows[[i]]$d[2])))
  d$model<-factor(d$model,levels=rev(names));d
 })
 output$ident_kpi<-renderUI({
  r<-result();a<-if(!is.null(r$age$theta))r$age else r$b
  div(class="metricgrid",kpi("Opening shorter",fmt(r$m$S),"Known age bands"),kpi("Opening longer",fmt(r$m$L),"Known age bands"),
      kpi("Conditional long rate",interval(a$theta),if(!is.null(r$age$theta))"Age eligibility" else "Monthly prefixes"),
      kpi("Identification width",pp(diff(a$theta)),"Not sampling error"))
 })
 bounds_plot<-reactive({
  d<-frames()
  dd<-rbind(data.frame(model=d$model,lo=d$lo,hi=d$hi,estimand="Longer-wait stop proportion (%)"),data.frame(model=d$model,lo=d$dl,hi=d$du,estimand="Longer minus shorter rate (pp)"))
  dd$label<-sprintf("%.1f to %.1f",100*dd$lo,100*dd$hi)
  ggplot(dd,aes(y=model,colour=model))+geom_vline(xintercept=0,colour="#aabac5",linetype=2)+geom_segment(aes(x=lo,xend=hi,yend=model),linewidth=4,lineend="round")+geom_point(aes(x=lo),size=3)+geom_point(aes(x=hi),size=3)+geom_text(aes(x=(lo+hi)/2,label=label),nudge_y=.22,size=3.2,show.legend=FALSE)+facet_wrap(~estimand,scales="free_x")+scale_colour_manual(values=c("Terminal totals"=blue,"Monthly prefixes"=teal,"Age eligibility"=purple))+scale_x_continuous(labels=scales::label_percent(),expand=expansion(mult=.12))+labs(x="Feasible value",y=NULL,colour=NULL)+theme(legend.position="none")
 })
 output$intervals<-renderPlotly(interactive_plot(bounds_plot()))
 publication_plot<-reactive({
  d<-frames()
  dd<-rbind(data.frame(model=d$model,lo=d$lo,hi=d$hi,estimand="Longer-wait stop proportion (%)"),data.frame(model=d$model,lo=d$dl,hi=d$du,estimand="Longer minus shorter rate (pp)"))
  dd$label<-sprintf("%.2f to %.2f",100*dd$lo,100*dd$hi)
  ggplot(dd,aes(y=model,colour=model))+geom_vline(xintercept=0,linetype=2,colour="#aabac5")+geom_segment(aes(x=100*lo,xend=100*hi,yend=model),linewidth=3.2,lineend="round")+geom_text(aes(x=50*(lo+hi),label=label),nudge_y=.22,size=3.4,show.legend=FALSE)+facet_wrap(~estimand,scales="free_x")+scale_colour_manual(values=c("Terminal totals"=blue,"Monthly prefixes"=teal,"Age eligibility"=purple))+scale_x_continuous(expand=expansion(mult=.14))+labs(title=paste("Conditional identification |",input$provider),subtitle=paste(input$start,"to",input$end,"| threshold",input$threshold,"weeks | other-source cap",input$cap,"%"),x="Feasible value (units in panel titles)",y=NULL,caption="Conditional model bounds, not confidence intervals. Source: NHS England RTT extracts.")+theme(legend.position="none",plot.caption=element_text(hjust=0),axis.text.y=element_text(size=10))
 })
 output$fig<-downloadHandler(filename=function()paste0(input$provider,"-conditional-bounds.png"),content=function(file)ggsave(file,publication_plot(),device="png",width=12,height=5.5,dpi=600,bg="white"))
 output$figpdf<-downloadHandler(filename=function()paste0(input$provider,"-conditional-bounds.pdf"),content=function(file)ggsave(file,publication_plot(),device="pdf",width=12,height=5.5,bg="white"))
 output$interpret<-renderUI({
  r<-result();a<-if(!is.null(r$age$theta))r$age else r$b
  div(insight(strong("Conditional interpretation: "),paste("Longer-wait stop proportion is bounded by",interval(a$theta),"; difference is",interval(a$d,pp),".",decision(a$d,input$delta/100),"at the selected margin.")),
  if(isTRUE(input$age)&&is.null(r$age$theta))div(class="caution",paste("Age model unavailable:",r$age$reason,". Displaying count-only results, not an age-model conclusion.")),
  p(class="muted","The scenario cap is not verified. A lower rate is not evidence of clinical neglect or deterioration over calendar time."))
 })
 output$horizons<-renderPlotly({
  r<-result();m<-r$m
  d<-do.call(rbind,lapply(seq_along(m$C),function(i){
    b<-count_bounds(m$S,m$L,m$A[seq_len(i)],m$C[seq_len(i)],r$B[seq_len(i)])
    data.frame(month=m$months[i+1],lo=b$theta[1],hi=b$theta[2])
  }))
  interactive_plot(ggplot(d,aes(month,group=1))+geom_ribbon(aes(ymin=lo,ymax=hi),fill=teal,alpha=.19)+geom_line(aes(y=lo),colour=teal,linewidth=1.1)+geom_line(aes(y=hi),colour=blue,linewidth=1.1)+geom_point(aes(y=lo),colour=teal)+geom_point(aes(y=hi),colour=blue)+scale_y_continuous(limits=c(0,1),labels=scales::label_percent())+labs(x="Completion horizon",y="Feasible longer rate"))
 })
 output$widths<-renderPlotly({
  d<-frames();d$width<-d$hi-d$lo
  interactive_plot(ggplot(d,aes(model,width,fill=model))+geom_col(width=.6)+coord_flip()+scale_fill_manual(values=c("Terminal totals"=blue,"Monthly prefixes"=teal,"Age eligibility"=purple))+scale_y_continuous(labels=scales::label_percent(),limits=c(0,1))+labs(x=NULL,y="Identification width",fill=NULL)+theme(legend.position="none"))
 })
 output$constraints<-renderTable({
  r<-result();m<-r$m;data.frame(month=m$months[-1],cumulative_stops=cumsum(m$C),cumulative_new=cumsum(m$A),cumulative_other_cap=cumsum(r$B),prefix_min_opening=pmax(0,cumsum(m$C-m$A-r$B)),prefix_min_long=pmax(0,cumsum(m$C-m$A-r$B)-m$S))
 },digits=0,striped=TRUE)
 sensitivity<-reactive({
  m<-model_data()
  do.call(rbind,lapply(0:100,function(cap){
    b<-count_bounds(m$S,m$L,m$A,m$C,caps(m,cap))
    if(is.null(b))return(data.frame(cap=cap,lo=NA_real_,hi=NA_real_))
    data.frame(cap=cap,lo=b$d[1],hi=b$d[2])
  }))
 })
 output$sensitivity<-renderPlotly({
  d<-sensitivity();delta<-input$delta/100
  interactive_plot(ggplot(d,aes(cap))+annotate("rect",xmin=0,xmax=100,ymin=-delta,ymax=delta,fill="#f0ce87",alpha=.3)+geom_ribbon(aes(ymin=lo,ymax=hi),fill=teal,alpha=.25)+geom_line(aes(y=lo),colour=teal,linewidth=1.1,na.rm=TRUE)+geom_line(aes(y=hi),colour=blue,linewidth=1.1,na.rm=TRUE)+geom_vline(xintercept=input$cap,colour=purple,linetype=2)+geom_hline(yintercept=0,colour=navy)+scale_y_continuous(labels=scales::label_percent(),limits=c(-1,1))+labs(x="Other-source cap per month (% of opening stock)",y="Difference in stop proportions",subtitle="Shaded region = feasible values; blank = infeasible caps"))
 })
 output$robust_text<-renderUI({
  m<-model_data();validate(need(input$stress>=input$cap,"Stress maximum must be at least the selected cap."))
  b0<-count_bounds(m$S,m$L,m$A,m$C,caps(m,input$cap));b<-count_bounds(m$S,m$L,m$A,m$C,caps(m,input$stress))
  validate(need(!is.null(b0)&&!is.null(b),"Sensitivity range includes an infeasible selected cap."))
  insight(strong("Worst-cap count-model result: "),paste("At the largest cap:",interval(b$d,pp),".",decision(b$d,input$delta/100),"."),if(decision(b$d,input$delta/100)=="Inconclusive")" A directional conclusion is not robust to the largest declared cap; narrower caps may yield a direction." else " The same direction holds at every feasible smaller cap in the selected range, conditional on the model. This is not a clinical conclusion.")
 })
 age_stress<-reactive({
  validate(need(isTRUE(input$age_stress)&&isTRUE(input$age),"Enable age eligibility and this optional stress test to compute the benchmark optimisations."))
  m<-model_data();validate(need(length(m$A)<=6,"Age stress test supports up to six transition months."));cs<-sort(unique(c(0,5,10,30,100,input$cap,input$stress)))
  withProgress(message="Optimising clock-age stress scenarios",value=0,{
   do.call(rbind,lapply(cs,function(v){
    incProgress(1/length(cs),detail=paste(v,"% cap"))
    a<-age_network(m$open,m$cm,m$A,caps(m,v),m$months,input$threshold)
    data.frame(cap=v,lo=if(is.null(a$d))NA_real_ else a$d[1],hi=if(is.null(a$d))NA_real_ else a$d[2],status=if(is.null(a$d))a$reason else "Feasible")
   }))
  })
 })
 output$age_sensitivity<-renderPlotly({
  d<-age_stress();ok<-d[!is.na(d$lo),];bad<-d[is.na(d$lo),];delta<-input$delta/100
  validate(need(nrow(ok)>0,"No optimised feasible age scenarios among tested caps."))
  p<-ggplot(ok,aes(cap))+annotate("rect",xmin=0,xmax=100,ymin=-delta,ymax=delta,fill=orange,alpha=.18)+geom_hline(yintercept=0,colour=navy)+geom_linerange(aes(ymin=lo,ymax=hi),linewidth=2,colour=purple)+geom_point(aes(y=lo),colour=purple,size=2.5)+geom_point(aes(y=hi),colour=purple,size=2.5)+scale_x_continuous(limits=c(0,100))+scale_y_continuous(limits=c(-1,1),labels=scales::label_percent())+labs(x="Tested source cap (%)",y="Longer minus shorter rate",subtitle="Discrete tested caps; no interpolation")
  if(nrow(bad)>0)p<-p+geom_point(data=bad,aes(cap,0),inherit.aes=FALSE,shape=4,colour=red,size=4)
  interactive_plot(p)
 })
 output$age_stress_note<-renderUI({
  d<-age_stress();z<-d[d$cap==input$stress,]
  div(class="insight",paste(sum(d$status=="Feasible"),"of",nrow(d),"tested caps optimised. Red cross = unavailable optimisation (not zero difference)."),
   if(nrow(z)==1&&is.finite(z$lo))paste("At the stress maximum:",interval(c(z$lo,z$hi),pp),".",decision(c(z$lo,z$hi),input$delta/100),".") else "Stress maximum unavailable in the age model.")
 })
 output$decisionmap<-renderPlotly({
  s<-sensitivity();margins<-0:50
  zz<-outer(margins,seq_len(nrow(s)),Vectorize(function(m,i){
    if(is.na(s$lo[i]))return(0)
    if(s$hi[i]< -m/100)return(1)
    if(s$lo[i]>m/100)return(3)
    2
  }))
  cols<-list(list(0,"#a7b4be"),list(1/6,"#a7b4be"),list(1/6,red),list(.5,red),list(.5,orange),list(5/6,orange),list(5/6,teal),list(1,teal))
  plot_ly(x=s$cap,y=margins,z=zz,type="heatmap",zmin=0,zmax=3,colorscale=cols,
    colorbar=list(tickvals=0:3,ticktext=c("Infeasible","Lower","Inconclusive","Higher")),
    hovertemplate="Cap %{x}%<br>Margin %{y} pp<extra></extra>") %>%
    add_markers(x=input$cap,y=input$delta,inherit=FALSE,marker=list(color="white",size=10,line=list(color=navy,width=2)),showlegend=FALSE) %>%
    layout(xaxis=list(title="Other-source cap (%)"),yaxis=list(title="Decision margin (pp)"),margin=list(b=70,r=100)) %>%
    config(displaylogo=FALSE,toImageButtonOptions=list(format="png",scale=3))
 })
 query_data<-reactive({
  r<-result();m<-r$m;O<-round(r$b$O[1]+input$query/100*diff(r$b$O))
  list(r=r,O=O,after=known_O(m$S,m$L,O))
 })
 output$query_summary<-renderUI({
  q<-query_data();div(class="metricgrid",kpi("Feasible query range",paste(fmt(q$r$b$O),collapse="–"),"Count model"),kpi("Hypothetical answer",fmt(q$O),"Not observed"),kpi("Before query",interval(q$r$b$theta),"Longer-wait rate"),kpi("After query",interval(q$after$theta),"Hypothetical identification"))
 })
 query_fig<-function(before,after,title){
  d<-query_comparison(before,after)
  q<-rbind(data.frame(estimand=d$estimand,model="Before query",lo=d$before_lo,hi=d$before_hi),
           data.frame(estimand=d$estimand,model="After query",lo=d$after_lo,hi=d$after_hi))
  q$model<-factor(q$model,levels=c("After query","Before query"))
  q$label<-sprintf("%.2f to %.2f",100*q$lo,100*q$hi)
  anchors<-data.frame(estimand=d$estimand,x=c(0,-100),x2=c(100,100),model="Before query")
  ggplot(q,aes(y=model,colour=model))+geom_blank(data=anchors,aes(x=x),inherit.aes=FALSE)+
    geom_blank(data=anchors,aes(x=x2),inherit.aes=FALSE)+geom_vline(xintercept=0,linetype=2,colour="#aabac5")+
    geom_segment(aes(x=100*lo,xend=100*hi,yend=model),linewidth=3.5,lineend="round")+
    geom_text(aes(x=50*(lo+hi),label=label),nudge_y=.22,size=3.4,show.legend=FALSE)+
    facet_wrap(~estimand,scales="free_x")+scale_colour_manual(values=c("Before query"=blue,"After query"=teal))+
    scale_x_continuous(expand=expansion(mult=.12))+labs(x="Feasible value (units in panel titles)",y=NULL,subtitle=title)+theme(legend.position="none")
 }
 compare_table<-function(d){
  data.frame(Estimand=d$estimand,Before=sprintf("%.2f to %.2f",100*d$before_lo,100*d$before_hi),
    After=sprintf("%.2f to %.2f",100*d$after_lo,100*d$after_hi),
    Width_gain_pp=round(d$gain_pp,3),Relative_gain_percent=round(d$relative_gain_percent,2),check.names=FALSE)
 }
 count_fig<-reactive({q<-query_data();query_fig(q$r$b,q$after,paste("Count model | hypothetical opening stops:",fmt(q$O)))})
 output$voi<-renderPlotly(interactive_plot(count_fig()))
 output$count_query_compare<-renderTable({q<-query_data();compare_table(query_comparison(q$r$b,q$after))},digits=3)
 output$voi_curve<-renderPlotly({
  q<-query_data();m<-q$r$m;os<-sort(unique(c(round(seq(q$r$b$O[1],q$r$b$O[2],length.out=101)),q$O)))
  d<-do.call(rbind,lapply(os,function(o){
   g<-query_comparison(q$r$b,known_O(m$S,m$L,o))
   data.frame(O=o,gain=g$gain_pp,estimand=c("Longer-wait rate","Rate difference"))
  }))
  interactive_plot(ggplot(d,aes(O,gain,colour=estimand))+geom_line(linewidth=1.25)+geom_vline(xintercept=q$O,colour="#617581",linetype=2)+scale_colour_manual(values=c("Longer-wait rate"=teal,"Rate difference"=purple))+scale_x_continuous(labels=number_axis)+labs(x="Possible answer to additional query",y="Width reduction (pp)",colour=NULL,subtitle="No probability assigned to any hypothetical answer"))
 })
 output$voi_text<-renderUI({
  q<-query_data();m<-q$r$m;lo<-q$r$b$O[1];hi<-q$r$b$O[2]
  os<-sort(unique(c(lo,hi,pmin(hi,pmax(lo,c(m$S,m$L))))))
  gains<-sapply(os,function(o)diff(q$r$b$theta)-diff(known_O(m$S,m$L,o)$theta))
  insight(strong("Information value: "),paste("This answer reduces uncertainty by",pp(diff(q$r$b$theta)-diff(q$after$theta)),". Across all feasible answers, width reduction ranges from",pp(min(gains)),"to",pp(max(gains)),". Conditional direction after query:",decision(q$after$d,input$delta/100),". This is not financial value or expected benefit."))
 })
 extended_data<-reactive({
  m<-model_data();validate(need(length(m$A)<=6,"Select up to six transition months."))
  q<-selected();q<-q[q$part=="incomplete" & q$month==input$end,]
  validate(need(nrow(q)==1,"Closing age profile unavailable."))
  cl<-c(as.numeric(unlist(q[1,bands],use.names=FALSE)),q$unknown)
  validate(need(sum(cl)==q$total,"Closing age bins do not reconcile."))
  list(m=m,B=caps(m,input$cap),closing=cl)
 })
 stock_result<-reactive({
  validate(need(isTRUE(input$stock_model),"Enable terminal-stock optimisation."))
  d<-extended_data()
  withProgress(message="Optimising terminal-stock constraints",value=.4,{
    extended_network(d$m$open,d$m$cm,d$m$A,d$B,d$m$months,input$threshold,closing=d$closing)
  })
 })
 output$stock_model_text<-renderUI({
  z<-stock_result();if(is.null(z$theta))return(div(class="caution",z$reason))
  insight(strong("Terminal-stock model: "),paste("Longer rate",interval(z$theta),"; rate difference",interval(z$d,pp),".",decision(z$d,input$delta/100),". Conditional optimum for this relaxation; not linked outcomes."))
 })
 simple_intervals<-function(rows,labels){
  d<-do.call(rbind,lapply(seq_along(rows),function(i)data.frame(model=labels[i],lo=rows[[i]]$theta[1],hi=rows[[i]]$theta[2])))
  d$model<-factor(d$model,levels=rev(labels))
  ggplot(d,aes(y=model,colour=model))+geom_segment(aes(x=lo,xend=hi,yend=model),linewidth=5,lineend="round")+geom_point(aes(x=lo),size=3)+geom_point(aes(x=hi),size=3)+scale_x_continuous(limits=c(0,1),labels=scales::label_percent())+labs(x="Feasible opening longer-wait stop rate",y=NULL)+theme(legend.position="none")
 }
 output$stock_intervals<-renderPlotly({
  r<-result();z<-stock_result();validate(need(!is.null(z$theta),"No available terminal-stock optimum."))
  rows<-list(r$b);labels<-"Count only"
  if(!is.null(r$age$theta)){rows<-c(rows,list(r$age));labels<-c(labels,"Clock-age eligibility")}
  interactive_plot(simple_intervals(c(rows,list(z)),c(labels,"Plus terminal stock")))
 })
 age_base<-reactive({
  validate(need(isTRUE(input$age_query),"Enable age-informed query experiment."))
  d<-extended_data()
  z<-if(isTRUE(input$stock_model))stock_result() else extended_network(d$m$open,d$m$cm,d$m$A,d$B,d$m$months,input$threshold)
  validate(need(!is.null(z$theta),if(is.null(z$reason))"No optimum" else z$reason))
  list(d=d,z=z)
 })
 age_after<-reactive({
  a<-age_base();d<-a$d;z<-a$z
  lo<-ceiling(z$O[1]-1e-6);hi<-floor(z$O[2]+1e-6)
  validate(need(lo<=hi,"No integer query answer in LP range."))
  O<-round(lo+input$age_query_position/100*(hi-lo))
  w<-extended_network(d$m$open,d$m$cm,d$m$A,d$B,d$m$months,input$threshold,
    closing=if(isTRUE(input$stock_model))d$closing else NULL,O=O)
  validate(need(!is.null(w$theta),paste("Hypothetical answer unavailable:",w$reason)))
  list(z=z,w=w,O=O)
 })
 output$age_query_text<-renderUI({
  a<-age_after()
  div(class="metricgrid",kpi("Feasible opening-stop range",paste(fmt(a$z$O),collapse="–"),"Conditional model"),
   kpi("Hypothetical answer",fmt(a$O),"Not observed"),kpi("After query",interval(a$w$theta),"LP outer interval"),
   kpi("Rate width gain",sprintf("%.2f pp",query_comparison(a$z,a$w)$gain_pp[1]),"Conditional LP comparison"))
 })
 age_fig<-reactive({a<-age_after();query_fig(a$z,a$w,paste(if(isTRUE(input$stock_model))"Terminal-stock model" else "Age model","| hypothetical opening stops:",fmt(a$O)))})
 output$age_query_plot<-renderPlotly(interactive_plot(age_fig()))
 output$age_query_compare<-renderTable({a<-age_after();compare_table(query_comparison(a$z,a$w))},digits=3)
 output$age_query_interpretation<-renderUI({
  a<-age_after();g<-query_comparison(a$z,a$w)
  insight(strong("Information gain differs by estimand: "),sprintf("Longer-wait rate width: %.2f pp reduction; rate-difference width: %.2f pp reduction. ",g$gain_pp[1],g$gain_pp[2]),
   paste("Conditional classification after the hypothetical answer:",decision(a$w$d,input$delta/100),". Neither answer nor benefit is observed."))
 })
 output$export<-downloadHandler(filename=function()paste0(input$provider,"-research-v2.1.zip"),content=function(file){
  folder<-tempfile("research_v21_");dir.create(folder);on.exit(unlink(folder,recursive=TRUE),add=TRUE)
  write_table<-function(data,name)write.csv(data,file.path(folder,name),row.names=FALSE)
  log<-data.frame(component=character(),status=character(),detail=character())
  record<-function(name,status,detail="")log<<-rbind(log,data.frame(component=name,status=status,detail=detail))
  attempt<-function(name,expr){
   tryCatch({force(expr);record(name,"OK")},error=function(e){
    msg<-conditionMessage(e);if(!nzchar(msg))msg<-"Unavailable for selected inputs."
    record(name,"Unavailable",msg)
   })
  }
  save_figures<-function(name,p){
   # Separate catches so PDF failure does not suppress PNG or vice versa.
   attempt(paste0(name,".png"),ggsave(file.path(folder,paste0(name,".png")),p(),device="png",width=12,height=6,dpi=600,bg="white"))
   attempt(paste0(name,".pdf"),ggsave(file.path(folder,paste0(name,".pdf")),p(),device="pdf",width=12,height=6,bg="white"))
  }
  meta<-data.frame(provider=input$provider,threshold=input$threshold,start=input$start,end=input$end,
   cap_percent=input$cap,stress_cap=input$stress,margin_pp=input$delta,conditional_enabled=isTRUE(input$assume),
   age_enabled=isTRUE(input$age),age_stress_enabled=isTRUE(input$age_stress),stock_enabled=isTRUE(input$stock_model),
   age_query_enabled=isTRUE(input$age_query),count_query_position=input$query,age_query_position=input$age_query_position,
   minimum_peer_stock=input$min_stock,raw_percentage_scale=isTRUE(input$full_scale),
   active_tab=input$tab,version=version_label)
  write_table(meta,"scenario.csv")
  write_table(selected(),"selected_provider_bands.csv")
  write_table(stock(),"monthly_stock.csv")
  attempt("Observed flows",{f<-flow();f$provider<-input$provider;write_table(f,"observed_flows.csv")})
  attempt("Provider peers",write_table(peer_data(),"peer_candidates.csv"))
  attempt("Included peers",write_table(peer_included(),"peer_included.csv"))
  writeLines(capture.output(sessionInfo()),file.path(folder,"session_info.txt"))
  packages<-c("shiny","ggplot2","plotly","lpSolve","scales","zip")
  write_table(data.frame(package=packages,version=vapply(packages,function(p)as.character(utils::packageVersion(p)),character(1))),"package_versions.csv")
  file.copy(c("data/sources.tsv","data/extract_audit.csv","data/crosscheck.csv"),folder)
  save_figures("stock_flow_bridge",bridge_plot)
  if(isTRUE(input$assume)){
   attempt("Identification and cohort inputs",{
    r<-result();m<-r$m
    write_table(data.frame(shorter=m$S,longer=m$L,opening_total=m$N),"opening_cohort.csv")
    write_table(data.frame(month=m$months[-1],new=m$A,stops=m$C,other_cap=r$B),"model_inputs.csv")
    write_table(frames(),"identification_results.csv")
    if(isTRUE(input$age)&&is.null(r$age$theta))record("Clock-age eligibility","Unavailable",r$age$reason)
   })
   attempt("Count sensitivity",write_table(sensitivity(),"count_sensitivity.csv"))
   attempt("Rolling monitoring",write_table(monitoring(),"rolling_monitoring.csv"))
   attempt("Count information query",{
    q<-query_data();g<-query_comparison(q$r$b,q$after)
    write_table(cbind(hypothetical_O=q$O,feasible_O_lower=q$r$b$O[1],feasible_O_upper=q$r$b$O[2],g),"count_information_query.csv")
   })
   if(isTRUE(input$age_stress)&&isTRUE(input$age))attempt("Age stress",write_table(age_stress(),"age_stress.csv"))
   if(isTRUE(input$stock_model))attempt("Terminal stock",{
    z<-stock_result()
    write_table(data.frame(status=if(is.null(z$theta))z$reason else "Conditional optimum",lo=if(is.null(z$theta))NA else z$theta[1],hi=if(is.null(z$theta))NA else z$theta[2],d_lo=if(is.null(z$d))NA else z$d[1],d_hi=if(is.null(z$d))NA else z$d[2],O_lo=if(is.null(z$O))NA else z$O[1],O_hi=if(is.null(z$O))NA else z$O[2]),"terminal_stock.csv")
    if(is.null(z$theta))record("Terminal-stock optimum","Unavailable",z$reason)
   })
   if(isTRUE(input$age_query))attempt("Age information query",{
    a<-age_after();g<-query_comparison(a$z,a$w)
    write_table(cbind(hypothetical_O=a$O,feasible_O_lower=a$z$O[1],feasible_O_upper=a$z$O[2],baseline=if(isTRUE(input$stock_model))"Terminal stock" else "Clock age",status="LP outer interval",g),"age_information_query.csv")
   })
   save_figures("identification",publication_plot)
   save_figures("count_query",count_fig)
   save_figures("longitudinal_monitor",monitor_fig)
   save_figures("longitudinal_width",monitor_width_fig)
   if(isTRUE(input$age_query))save_figures("age_query",age_fig)
  }else record("Conditional analysis","Disabled","No conditional results requested.")
  # Complete application snapshot with frozen processed data; raw archives remain separate.
  appdir<-file.path(folder,"app_snapshot");dir.create(appdir)
  items<-c("app.R","engine.R","engine_v2.R","research_helpers.R","run.R","README.md","M0_BACKGROUND.md","verify_bundle.R","data","tests","www")
  stopifnot(all(file.copy(items,appdir,recursive=TRUE)))
  stopifnot(file.copy("verify_bundle.R",folder))
  write_table(log,"export_status.csv")
  writeLines(c(
   "NHS Pathway Research Studio 2.1 | research use only.",
   "Read scenario.csv for all selected controls. Rates and differences in *_lo/*_hi/*_width columns are proportions; multiply by 100 for percentage points. gain_pp and relative_gain_percent already use their named units.",
   "The peer tables use a percentage-valued rate column. Monthly observed flows are separate from horizon-level bounds.",
   "Start in this extracted folder and run source('verify_bundle.R') to check exported file checksums and available selected-scenario numerical results. Missing/disabled components are not counted as verified.",
   "To reproduce the user interface, open app_snapshot in RStudio, install the packages listed in package_versions.csv, source the test scripts and run shiny::runApp('.'). Apply the controls in scenario.csv. Exact package version differences can affect appearance.",
   "app_snapshot includes the frozen processed data, app source and validation scripts. Raw NHS archives are not included; the original source URLs and SHA-256 fingerprints are in sources.tsv and extract_audit.csv.",
   "Inspect export_status.csv: unavailable components are recorded explicitly, not silently imputed. Some optional analyses are limited to six transition months.",
   "Age query uses a continuous outer relaxation. No patient linkage, validated transfer cap, operational/clinical recommendation, causal inference or expected monetary benefit.",
   "The MD5 manifest detects accidental changes, not authenticity or cryptographic security."),file.path(folder,"README.txt"))
  files<-list.files(folder,recursive=TRUE,full.names=TRUE)
  write_table(data.frame(path=substring(files,nchar(folder)+2),md5=unname(tools::md5sum(files))),"manifest_md5.csv")
  zip::zipr(file,list.files(folder,full.names=TRUE),root=folder)
 })
 monitoring<-reactive({
  validate(need(isTRUE(input$assume),"Enable conditional cohort analysis."))
  x<-selected();s<-stock()
  out<-lapply(seq_len(length(months)-1),function(i){
   o<-s[s$month==months[i],];m<-months[i+1]
   a<-val(x,m,"new");u<-val(x,m,"admitted");v<-val(x,m,"nonadmitted")
   if(nrow(o)!=1||anyNA(c(a,u,v))||o$unknown!=0||o$short<=0||o$long<=0)return(data.frame(month=m,lo=NA_real_,hi=NA_real_,dl=NA_real_,du=NA_real_,state="Missing / unsupported"))
   b<-count_bounds(o$short,o$long,a,u+v,floor(o$total*input$cap/100))
   if(is.null(b))return(data.frame(month=m,lo=NA_real_,hi=NA_real_,dl=NA_real_,du=NA_real_,state="Infeasible"))
   data.frame(month=m,lo=b$theta[1],hi=b$theta[2],dl=b$d[1],du=b$d[2],state=decision(b$d,input$delta/100))
  })
  do.call(rbind,out)
 })
 output$monitor_summary<-renderUI({
  d<-monitoring();insight(paste(sum(is.finite(d$lo)),"of",nrow(d),"monthly transitions have feasible count bounds;",sum(d$state=="Inconclusive"),"are inconclusive at the selected margin. No statistical process-control false-alarm calibration has been applied."))
 })
 monitor_fig<-reactive({
  d<-monitoring();d$date<-as.Date(paste0(d$month,"-01"));delta<-input$delta/100
  validate(need(any(is.finite(d$dl)),"No feasible transitions."))
  ggplot(d,aes(date))+annotate("rect",xmin=min(d$date)-15,xmax=max(d$date)+15,ymin=-delta,ymax=delta,fill=orange,alpha=.13)+
   geom_hline(yintercept=c(-delta,delta),linetype=2,colour="#9b783d")+geom_hline(yintercept=0)+
   geom_linerange(aes(ymin=dl,ymax=du,colour=state),linewidth=2.8,na.rm=TRUE)+geom_point(aes(y=dl,colour=state),na.rm=TRUE)+geom_point(aes(y=du,colour=state),na.rm=TRUE)+
   scale_colour_manual(values=c("Inconclusive"=orange,"Lower longer-wait completion rate"=red,"Higher longer-wait completion rate"=teal))+
   scale_y_continuous(labels=function(x) paste0(100*x," pp"),limits=c(-1,1))+labs(x="End month",y="Conditional rate difference",colour=NULL,subtitle=paste("Shaded band:",input$delta,"pp decision margin; not control limits"))
 })
 output$monitor_plot<-renderPlotly(interactive_plot(monitor_fig()))
 monitor_width_fig<-reactive({
  d<-monitoring();d$date<-as.Date(paste0(d$month,"-01"));d$rate<-100*(d$hi-d$lo);d$difference<-100*(d$du-d$dl)
  q<-rbind(data.frame(date=d$date,width=d$rate,estimand="Longer-wait rate"),data.frame(date=d$date,width=d$difference,estimand="Rate difference"))
  ggplot(q,aes(date,width,colour=estimand))+geom_line(linewidth=1,na.rm=TRUE)+geom_point(size=2,na.rm=TRUE)+
    scale_colour_manual(values=c("Longer-wait rate"=teal,"Rate difference"=purple))+labs(x="End month",y="Interval width (pp)",colour=NULL,subtitle="Each month refers to a different opening cohort")
 })
 output$monitor_width<-renderPlotly(interactive_plot(monitor_width_fig()))
 output$monitor_table<-renderTable(monitoring(),digits=4)
 register_figure<-function(id,fig){
  output[[paste0(id,"_png")]]<-downloadHandler(filename=function()paste0(input$provider,"-",id,".png"),content=function(file)ggsave(file,fig(),device="png",width=12,height=6,dpi=600,bg="white"))
  output[[paste0(id,"_pdf")]]<-downloadHandler(filename=function()paste0(input$provider,"-",id,".pdf"),content=function(file)ggsave(file,fig(),device="pdf",width=12,height=6,bg="white"))
 }
 register_figure("bridge",bridge_plot);register_figure("count",count_fig);register_figure("age",age_fig);register_figure("monitor",monitor_fig)
 output$cross<-renderTable(read.csv("data/crosscheck.csv"),digits=0)
 output$audit<-renderTable(read.csv("data/extract_audit.csv")[,c("archive","raw_rows","selected_rows","provider_part_groups","excluded_groups")],digits=0)
}
shinyApp(ui,server)
