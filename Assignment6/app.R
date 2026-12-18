# BDA400 Assignment 6 | Azhar Mohyuddin
# AI assistance: ChatGPT helped draft code, verification and documentation.
# See README.md for launch instructions, methodology and verification status.

# STEP 1 - Data collection and setup
library(shiny)
library(ggplot2)
library(quantmod)

portfolio <- c("AAPL", "MSFT", "KO")

clean_prices <- function(x) {
  columns <- c("Date","Open","High","Low","Close","Volume","Adjusted")
  if (!all(columns[1:6] %in% names(x)))
    stop("Data must contain Date, Open, High, Low, Close and Volume.")
  has_adjusted <- "Adjusted" %in% names(x)
  if (!has_adjusted) x$Adjusted <- x$Close
  x <- x[,columns]
  x$Date <- as.Date(as.character(x$Date), format="%Y-%m-%d")
  for (nm in columns[-1]) x[[nm]] <- suppressWarnings(as.numeric(as.character(x[[nm]])))
  valid <- !is.na(x$Date)
  for (nm in columns[-1]) valid <- valid & is.finite(x[[nm]])
  valid <- valid & x$Open > 0 & x$High > 0 & x$Low > 0 &
    x$Close > 0 & x$Adjusted > 0 & x$Volume >= 0 &
    x$High >= pmax(x$Open,x$Close,x$Low) & x$Low <= pmin(x$Open,x$Close)
  x <- x[valid, , drop=FALSE]
  x <- x[order(x$Date), , drop=FALSE]
  x <- x[!duplicated(x$Date,fromLast=TRUE), , drop=FALSE]
  if (!nrow(x)) stop("No valid price observations were available.")
  rownames(x) <- NULL
  attr(x,"adjusted_available") <- has_adjusted
  x
}

read_snapshot <- function(symbol) {
  path <- file.path("data",paste0(symbol,"_prices.csv"))
  if (!file.exists(path)) stop("No bundled snapshot for this symbol.")
  clean_prices(read.csv(path,stringsAsFactors=FALSE))
}

fetch_yahoo <- function(symbol,from,to) {
  z <- quantmod::getSymbols(symbol,src="yahoo",from=from,
                            to=to+1,auto.assign=FALSE)
  x <- data.frame(Date=as.Date(zoo::index(z)),
    Open=as.numeric(quantmod::Op(z)), High=as.numeric(quantmod::Hi(z)),
    Low=as.numeric(quantmod::Lo(z)), Close=as.numeric(quantmod::Cl(z)),
    Volume=as.numeric(quantmod::Vo(z)), Adjusted=as.numeric(quantmod::Ad(z)))
  clean_prices(x)
}

get_prices <- function(symbol,source,from,to,csv=NULL) {
  if (source == "upload") {
    if (is.null(csv)) stop("Choose a CSV file first.")
    return(list(data=clean_prices(read.csv(csv,stringsAsFactors=FALSE)),
                source="Uploaded CSV",note="User-supplied price history."))
  }
  if (source == "snapshot")
    return(list(data=read_snapshot(symbol),source="Saved Yahoo Finance snapshot",
                note="Assignment 2 capture: historical 2025 data, not a live feed."))
  tryCatch({
    x <- fetch_yahoo(symbol,from,to)
    list(data=x,source="Yahoo Finance (online)",note="Historical prices downloaded through quantmod.")
  },error=function(e) {
    x <- read_snapshot(symbol)
    list(data=x,source="Saved Yahoo Finance snapshot (fallback)",
         note=paste("Online request failed; showing cached historical rows if they overlap your dates.",
                    conditionMessage(e)))
  })
}

# Adjust daily OHLC consistently before constructing candles. Volume remains actual.
aggregate_prices <- function(x,frame,price_source) {
  if (price_source == "Adjusted") {
    ratio <- x$Adjusted/x$Close
    for (nm in c("Open","High","Low","Close")) x[[nm]] <- x[[nm]]*ratio
  }
  if (frame == "Daily") return(x)
  group <- if (frame=="Weekly")
    format(x$Date-(as.integer(format(x$Date,"%u"))-1),"%Y-%m-%d") else format(x$Date,"%Y-%m")
  a <- do.call(rbind,lapply(split(x,group),function(d)
    data.frame(Date=tail(d$Date,1),Open=d$Open[1],High=max(d$High),
      Low=min(d$Low),Close=tail(d$Close,1),Volume=sum(d$Volume),
      Adjusted=tail(d$Adjusted,1))))
  rownames(a) <- NULL
  a
}

# STEP 2/3 - Indicator computations carried forward from Assignment 5.
# Same compact SMA, first-observation EMA, MACD and Wilder RSI definitions.
sma <- function(data,period) {
  if(length(data)<period) return(numeric(0))
  vapply(seq_len(length(data)-period+1),function(i)
    sum(data[i:(i+period-1)])/period,numeric(1))
}
ema <- function(data,period) {
  if(!length(data)) return(numeric(0))
  out <- numeric(length(data)); out[1] <- data[1]; a <- 2/(period+1)
  if(length(data)>1) for(i in 2:length(data)) out[i] <- a*data[i]+(1-a)*out[i-1]
  out
}
macd <- function(data,short_period=12,long_period=26,signal_period=9) {
  m <- ema(data,short_period)-ema(data,long_period); s <- ema(m,signal_period)
  list(macd_line=m,signal_line=s,histogram=m-s)
}
rsi <- function(data,period=14) {
  n <- length(data); out <- rep(NA_real_,n)
  if(n<=period) return(out)
  d <- diff(data); g <- pmax(d,0); l <- pmax(-d,0)
  ag <- mean(g[seq_len(period)]); al <- mean(l[seq_len(period)])
  for(i in (period+1):n) {
    if(i>period+1) {ag <- ((period-1)*ag+g[i-1])/period; al <- ((period-1)*al+l[i-1])/period}
    out[i] <- if(ag==0 && al==0) 50 else if(al==0) 100 else 100-100/(1+ag/al)
  }
  out
}
pad <- function(x,n) c(rep(NA_real_,n-length(x)),x)

# STEP 4 - Trading rule: true crossings only. No signal across missing values.
cross_events <- function(a,b) {
  stopifnot(length(a)==length(b))
  out <- rep("Hold",length(a))
  if(length(a)>1) for(i in 2:length(a)) {
    if(!all(is.finite(c(a[i-1],a[i],b[i-1],b[i])))) next
    if(a[i]>b[i] && a[i-1]<=b[i-1]) out[i] <- "Buy"
    if(a[i]<b[i] && a[i-1]>=b[i-1]) out[i] <- "Sell"
  }
  out
}

add_indicators <- function(x,short_ma=20,long_ma=50,rsi_period=14,
                           strategy="MA",lower=30,upper=70) {
  stopifnot(short_ma>=1,long_ma>short_ma,rsi_period>=1,lower>=0,upper<=100,lower<upper)
  p <- x$Close; n <- length(p); m <- macd(p)
  x$ShortMA <- pad(sma(p,short_ma),n)
  x$LongMA <- pad(sma(p,long_ma),n)
  x$RSI <- rsi(p,rsi_period)
  x$MACD <- m$macd_line; x$MACDSignal <- m$signal_line; x$Histogram <- m$histogram
  if(strategy=="MA") {
    x$Signal <- cross_events(x$ShortMA,x$LongMA)
    x$Ready <- !is.na(x$ShortMA)&!is.na(x$LongMA)
  } else if(strategy=="MACD") {
    x$Signal <- cross_events(x$MACD,x$MACDSignal)
    # Suppress EMA seed effects until the long + signal periods have elapsed.
    x$Ready <- seq_len(n)>=35
  } else {
    buy <- cross_events(x$RSI,rep(lower,n))=="Buy"
    sell <- cross_events(x$RSI,rep(upper,n))=="Sell"
    x$Signal <- ifelse(buy,"Buy",ifelse(sell,"Sell","Hold"))
    x$Ready <- !is.na(x$RSI)
  }
  # Both current and prior values must have cleared the warm-up.
  prev_ready <- c(FALSE,head(x$Ready,-1))
  x$Signal[!(x$Ready & prev_ready)] <- "Hold"
  x
}

# STEP 2/3/4 - One chart with price and independently scaled aligned panels.
make_chart <- function(d,chart_type="Candlestick",overlays=c("MA","RSI","MACD"),
                       show_signals=TRUE,show_hold=FALSE,short_ma=20,long_ma=50,
                       rsi_period=14,lower=30,upper=70) {
  panels <- c("Price",if("RSI"%in%overlays) "RSI",if("MACD"%in%overlays) "MACD")
  panelize <- function(z,p) {z$Panel <- factor(p,levels=panels);z}
  price <- panelize(d,"Price")
  p <- ggplot() + geom_blank(data=price,aes(Date,Close))
  step <- if(nrow(d)>1) median(as.numeric(diff(d$Date))) else 1
  if(!is.finite(step)||step<=0) step <- 1
  width <- max(0.4,step*0.64)
  if(chart_type=="Candlestick") {
    price$Direction <- ifelse(price$Close>=price$Open,"Up","Down")
    price$Left <- price$Date-width/2;price$Right <- price$Date+width/2
    p <- p + geom_segment(data=price,aes(x=Date,xend=Date,y=Low,yend=High,color=Direction),linewidth=.35) +
      geom_rect(data=price,aes(xmin=Left,xmax=Right,ymin=pmin(Open,Close),
        ymax=pmax(Open,Close),fill=Direction),color=NA) +
      geom_segment(data=price[price$Open==price$Close,,drop=FALSE],
        aes(x=Left,xend=Right,y=Close,yend=Close,color=Direction),linewidth=.55)
  } else {
    if(chart_type=="Area") p <- p+geom_area(data=price,aes(Date,Close),fill="#b5d8d3",alpha=.65)
    p <- p+geom_line(data=price,aes(Date,Close),color="#173c51",linewidth=.7)
    if(nrow(price)==1) p <- p+geom_point(data=price,aes(Date,Close),color="#173c51",size=2)
  }
  if("MA"%in%overlays) {
    p <- p + geom_line(data=price,aes(Date,ShortMA,color=paste0("SMA ",short_ma)),linewidth=.65,na.rm=TRUE) +
      geom_line(data=price,aes(Date,LongMA,color=paste0("SMA ",long_ma)),linewidth=.65,na.rm=TRUE)
  }
  if(show_signals) {
    events <- price[price$Signal!="Hold",,drop=FALSE]
    events$Marker <- ifelse(events$Signal=="Buy",events$Low,events$High)
    if(nrow(events)) p <- p+geom_point(data=events,aes(Date,Marker,shape=Signal,color=Signal),size=3.1) +
      geom_text(data=events,aes(Date,Marker,label=Signal,color=Signal),
        vjust=ifelse(events$Signal=="Buy",1.6,-.8),size=2.8,fontface="bold",check_overlap=TRUE)
    if(show_hold) p <- p+geom_point(data=price[price$Signal=="Hold"&price$Ready,,drop=FALSE],
                                   aes(Date,Close,shape=Signal,color=Signal),alpha=.45,size=1.3)
  }
  if("RSI"%in%overlays) {
    rr <- panelize(d,"RSI");guide <- data.frame(Panel=factor("RSI",levels=panels),Threshold=c(lower,upper))
    p <- p+geom_line(data=rr,aes(Date,RSI),color="#155e75",linewidth=.65,na.rm=TRUE) +
      geom_hline(data=guide,aes(yintercept=Threshold),linetype="dashed",color="#a66c37",linewidth=.4) +
      geom_blank(data=panelize(data.frame(Date=rep(d$Date[1],2),Y=c(0,100)),"RSI"),aes(Date,Y))
  }
  if("MACD"%in%overlays) {
    mm <- panelize(d,"MACD");mm$HistDirection <- ifelse(mm$Histogram>=0,"Positive","Negative")
    p <- p+geom_col(data=mm,aes(Date,Histogram,fill=HistDirection),width=width,alpha=.55) +
      geom_line(data=mm,aes(Date,MACD,color="MACD"),linewidth=.6) +
      geom_line(data=mm,aes(Date,MACDSignal,color="Signal EMA"),linewidth=.6) +
      geom_hline(data=data.frame(Panel=factor("MACD",levels=panels)),aes(yintercept=0),color="#8695a0",linewidth=.35)
  }
  cs <- c(Up="#1c8979",Down="#d05e57",Buy="#16845f",Sell="#b43d3d",Hold="#73838e",
          MACD="#224e70","Signal EMA"="#d77942")
  cs[paste0("SMA ",short_ma)] <- "#e38e37";cs[paste0("SMA ",long_ma)] <- "#7255a1"
  p+facet_grid(Panel~.,scales="free_y",space="fixed",drop=FALSE) +
    scale_color_manual(values=cs,name=NULL) +
    scale_fill_manual(values=c(Up="#1c8979",Down="#d05e57",Positive="#45a391",Negative="#de8a7d"),name=NULL) +
    scale_shape_manual(values=c(Buy=24,Sell=25,Hold=16),name=NULL) +
    scale_x_date(date_labels="%b %Y",expand=expansion(mult=c(.025,.025))) +
    scale_y_continuous(expand=expansion(mult=c(.12,.13))) +
    labs(x=NULL,y=NULL,caption="Price in USD (or the CSV's supplied currency) | RSI: 0-100 | MACD: price units") +
    theme_minimal(base_size=12) +
    theme(panel.grid.minor=element_blank(),panel.grid.major.x=element_line(color="#ebf0f2"),
      panel.grid.major.y=element_line(color="#e0e8ed"),strip.text.y=element_text(angle=0,face="bold",color="#193d51"),
      strip.background=element_rect(fill="#e6eef1",color=NA),legend.position="bottom",
      legend.box="vertical",plot.caption=element_text(color="#526674",size=9,hjust=0))
}

# STEP 2 - Shiny user interface
ui <- fluidPage(
  tags$head(tags$style(HTML("
    body {background:#f3f6f7;color:#203647;font-family:Arial,sans-serif;}
    .container-fluid {max-width:1500px;padding:24px 28px;}
    .masthead {border-bottom:1px solid #d4e1e6;margin-bottom:20px;padding-bottom:15px;}
    .masthead h1 {font-size:30px;font-weight:700;margin:0 0 5px;color:#193d51;}
    .masthead p {font-size:13px;color:#607381;margin:0;}
    .well {background:#fff;border:1px solid #dce5e9;border-radius:10px;box-shadow:none;padding:17px;}
    .well h4 {font-weight:700;font-size:12px;text-transform:uppercase;letter-spacing:.07em;color:#476473;margin-top:19px;}
    .well h4:first-child {margin-top:0;}
    .well label {font-weight:600;font-size:13px;}
    .form-control,.selectize-input {border-radius:5px;border-color:#c4d4da;}
    .btn-default {background:#fff;color:#173c51;border-color:#a9bfc9;}
    .btn-primary {background:#176d65;border-color:#176d65;color:white;}
    .nav-tabs>li.active>a {font-weight:bold;color:#176d65;}
    .dashboard-panel {background:#fff;border:1px solid #dce5e9;border-radius:10px;padding:17px;margin-top:14px;}
    .metric {background:#fff;border:1px solid #dce5e9;border-radius:8px;padding:12px;margin-top:12px;min-height:100px;}
    .metric .key {font-size:11px;text-transform:uppercase;letter-spacing:.05em;color:#607381;}
    .metric .value {font-size:23px;font-weight:700;color:#193d51;line-height:1.35;}
    .metric .sub {font-size:11px;color:#607381;}
    .source-note {font-size:12px;color:#526674;padding:9px 12px;background:#eaf2f3;border-radius:6px;margin-top:12px;overflow-wrap:anywhere;}
    .small-note {font-size:12px;color:#607381;}
    .shiny-output-error-validation {color:#805124;padding:20px 8px;}
    @media(max-width:768px){.container-fluid{padding:14px}.masthead h1{font-size:24px}}
  "))),
  div(class="masthead",h1("Portfolio technical analysis"),
      p("BDA400 | Assignment 6 | Azhar Mohyuddin")),
  sidebarLayout(
    sidebarPanel(width=3,
      h4("Data"),
      selectInput("symbol","Portfolio symbol",choices=portfolio,selected="AAPL"),
      selectInput("data_source","Data source",choices=c("Yahoo Finance (online)"="yahoo",
        "Saved 2025 snapshot (offline)"="snapshot","Import OHLCV CSV"="upload"),selected="yahoo"),
      conditionalPanel("input.data_source === 'upload'",fileInput("csv","OHLCV CSV",accept=".csv"),
        helpText("Required columns: Date, Open, High, Low, Close, Volume. Adjusted is optional.")),
      dateRangeInput("date_range","Date range",start="2025-01-01",end="2025-12-31"),
      selectInput("time_frame","Time frame",choices=c("Daily","Weekly","Monthly")),
      radioButtons("price_source","Price basis",choices=c("Adjusted close"="Adjusted","Raw close"="Close"),selected="Adjusted"),
      actionButton("reload","Refresh data",class="btn-primary"),
      h4("Chart"),
      radioButtons("chart_type","Chart type",choices=c("Candlestick","Line","Area"),selected="Candlestick"),
      checkboxGroupInput("overlays","Technical indicators",
        choices=c("Moving averages"="MA","RSI"="RSI","MACD"="MACD"),selected=c("MA","RSI","MACD")),
      h4("Trading rule"),
      selectInput("strategy","Strategy",choices=c("SMA crossover"="MA","MACD crossover"="MACD","RSI threshold recovery/exit"="RSI")),
      fluidRow(column(6,numericInput("short_ma","Short SMA",20,min=1,max=99,step=1)),
               column(6,numericInput("long_ma","Long SMA",50,min=2,max=100,step=1))),
      numericInput("rsi_period","RSI period",14,min=2,max=100,step=1),
      sliderInput("thresholds","RSI lower / upper",min=0,max=100,value=c(30,70),step=1),
      checkboxInput("show_signals","Show Buy / Sell annotations",TRUE),
      checkboxInput("show_hold","Also mark Hold points",FALSE),
      p(class="small-note","Indicators use selected time-frame bars. Signals are hypothetical historical labels, not trade executions.")
    ),
    mainPanel(width=9,
      tabsetPanel(id="tabs",
        tabPanel("Dashboard",
          uiOutput("cards"),
          div(class="source-note",textOutput("source_status")),
          div(class="dashboard-panel",
            h3(textOutput("chart_title",inline=TRUE),style="font-size:18px;margin:0 0 5px;color:#193d51"),
            textOutput("chart_subtitle"),
            plotOutput("stock_chart",height="auto"),
            div(class="small-note",textOutput("warmup")),
            downloadButton("download_chart","Download chart (PNG)"))),
        tabPanel("Data and signals",
          div(class="dashboard-panel",h3("Signal counts"),tableOutput("signal_counts"),
              h3("Latest 20 bars"),tableOutput("data_table"),
              downloadButton("download_csv","Download all filtered rows (CSV)"))),
        tabPanel("Methodology",
          div(class="dashboard-panel",
            h3("Data and indicators"),
            p("Yahoo Finance provides daily open, high, low, close, volume and adjusted close. The saved Assignment 2 snapshot and CSV import support offline or alternative data. Adjusted price mode rescales OHLC consistently before aggregation."),
            p("Weekly/monthly bars use the first open, maximum high, minimum low, final close and summed volume. Moving averages are on the price chart; RSI and MACD are aligned panels on their own scales."),
            h3("Trading rules"),
            tags$ul(
              tags$li("SMA: Buy when the short SMA crosses from at/below to above the long SMA; Sell for the reverse crossing."),
              tags$li("MACD: Buy when MACD crosses above its 9-period signal; Sell when it crosses below. The first 34 bars are warm-up."),
              tags$li("RSI: Buy when RSI crosses upward through the lower threshold; Sell when it crosses downward through the upper threshold."),
              tags$li("Hold otherwise; no crossing is emitted until both consecutive bars have sufficient history.")),
            p("Signals are computed on completed bars and marked at their dates. The latest weekly/monthly bar can be incomplete when the selected end cuts through a period. No orders, positions, returns or transaction costs are modeled."),
            p("AI assistance: ChatGPT helped draft the code, verification and documentation. See README and the reference evidence.")
          ))
      )
    )
  )
)

# STEP 1-4 - Reactive Shiny server
server <- function(input,output,session) {
  loaded <- reactive({
    input$reload
    req(input$symbol,input$data_source,input$date_range,input$time_frame,input$long_ma,input$rsi_period)
    from <- as.Date(input$date_range[1]);to <- as.Date(input$date_range[2])
    validate(need(!is.na(from)&&!is.na(to)&&from<=to,"Choose a valid date range."))
    # Fetch warm-up history regardless of displayed date range.
    interval <- switch(input$time_frame,Daily=2,Weekly=7,Monthly=31)
    history_start <- from-(max(100,input$long_ma,input$rsi_period)*interval+40)
    tryCatch(get_prices(input$symbol,input$data_source,history_start,to,
      if(is.null(input$csv)) NULL else input$csv$datapath),
      error=function(e) {validate(need(FALSE,paste("Unable to load data:",conditionMessage(e))))})
  })
  computed <- reactive({
    req(input$short_ma,input$long_ma,input$rsi_period,input$thresholds,input$strategy,input$price_source)
    validate(need(input$short_ma>=1&&input$long_ma>input$short_ma&&
      input$short_ma==floor(input$short_ma)&&input$long_ma==floor(input$long_ma),"Short SMA must be a positive integer below the long SMA."),
      need(input$rsi_period>=2&&input$rsi_period==floor(input$rsi_period),"RSI period must be an integer of at least 2."),
      need(input$thresholds[1]<input$thresholds[2],"Lower RSI threshold must be below upper."))
    obj <- loaded();x <- obj$data
    x <- x[x$Date<=as.Date(input$date_range[2]),,drop=FALSE]
    validate(need(nrow(x)>0,"No historical data exists before the selected end date."))
    agg <- aggregate_prices(x,input$time_frame,input$price_source)
    full <- add_indicators(agg,input$short_ma,input$long_ma,input$rsi_period,
      input$strategy,input$thresholds[1],input$thresholds[2])
    d <- full[full$Date>=as.Date(input$date_range[1])&full$Date<=as.Date(input$date_range[2]),,drop=FALSE]
    validate(need(nrow(d)>0,"No rows match this date range. For the saved snapshot use 2025 dates."))
    d
  })
  plot_reactive <- reactive({
    d <- computed()
    make_chart(d,input$chart_type,input$overlays,input$show_signals,input$show_hold,
      input$short_ma,input$long_ma,input$rsi_period,input$thresholds[1],input$thresholds[2])
  })
  output$stock_chart <- renderPlot({print(plot_reactive())},
    height=function() 420+170*sum(c("RSI","MACD")%in%input$overlays),res=105)
  output$chart_title <- renderText(paste(input$symbol,input$time_frame,input$chart_type,sep=" | "))
  output$chart_subtitle <- renderText({
    d <- computed()
    paste(format(min(d$Date),"%d %b %Y"),"to",format(max(d$Date),"%d %b %Y"),
      "|",input$price_source,"price basis |",nrow(d),"bars")
  })
  output$source_status <- renderText({
    obj <- loaded()
    suffix <- if(!isTRUE(attr(obj$data,"adjusted_available"))&&input$price_source=="Adjusted")
      " CSV has no Adjusted column; raw close is used." else ""
    paste(obj$source,"—",obj$note,suffix)
  })
  output$cards <- renderUI({
    d <- computed();last <- tail(d,1)
    metric <- function(key,value,sub) column(3,div(class="metric",
      div(class="key",key),div(class="value",value),div(class="sub",sub)))
    fluidRow(metric("Last price",sprintf("%.2f",last$Close),format(last$Date)),
      metric("Bars",nrow(d),input$time_frame),
      metric("Buy / Sell",paste(sum(d$Signal=="Buy"),sum(d$Signal=="Sell"),sep=" / "),input$strategy),
      metric("Latest label",last$Signal,if(isTRUE(last$Ready)) "Rule warm-up complete" else "Insufficient warm-up"))
  })
  output$warmup <- renderText({
    d <- computed();n <- sum(!d$Ready)
    paste(n,"displayed bars lack full rule warm-up and are labeled Hold.",
      "Buy/Sell markers indicate crossings; no position is carried forward.")
  })
  output$signal_counts <- renderTable({
    d <- computed()
    data.frame(Signal=c("Buy","Sell","Hold"),
      Count=as.integer(table(factor(d$Signal,levels=c("Buy","Sell","Hold")))))
  },digits=0)
  output$data_table <- renderTable({
    d <- tail(computed(),20)
    data.frame(Date=format(d$Date),Open=round(d$Open,2),Close=round(d$Close,2),
      SMA_short=round(d$ShortMA,2),SMA_long=round(d$LongMA,2),RSI=round(d$RSI,2),
      MACD=round(d$MACD,2),Signal=d$Signal)
  },digits=2,na="")
  output$download_csv <- downloadHandler(
    filename=function() paste0(input$symbol,"_",input$time_frame,"_dashboard.csv"),
    content=function(file) write.csv(computed(),file,row.names=FALSE))
  output$download_chart <- downloadHandler(
    filename=function() paste0(input$symbol,"_",input$time_frame,"_chart.png"),
    content=function(file) ggsave(file,plot=plot_reactive(),device="png",width=11,
      height=5+1.75*sum(c("RSI","MACD")%in%input$overlays),dpi=160))
}

shinyApp(ui,server)
