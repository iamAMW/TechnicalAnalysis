# AI assistance: ChatGPT drafted the tests. Run in R after package installation.
# Sourcing app.R creates the Shiny app object without opening it.
source("app.R",local=TRUE)
check <- function(label,actual,expected) {
  if(!isTRUE(all.equal(actual,expected,tolerance=1e-8,check.attributes=FALSE))) stop(paste("FAIL:",label))
  cat("PASS:",label,"\n")
}
check("SMA",sma(1:5,3),c(2,3,4))
check("EMA",ema(c(10,13,16),2),c(10,12,44/3))
m <- macd(c(10,13,16),2,3,2)
check("MACD",m$macd_line,c(0,1/2,11/12))
check("MACD histogram",m$histogram,c(0,1/6,7/36))
check("RSI",rsi(c(10,12,11,14),2),c(NA,NA,200/3,800/9))
check("Crossings",cross_events(c(0,2,1,0,2),rep(1,5)),c("Hold","Buy","Hold","Sell","Buy"))
check("Missing pairs",cross_events(c(0,NA,2),rep(1,3)),rep("Hold",3))
for(s in portfolio) {
  x <- read_snapshot(s)
  check(paste(s,"daily rows"),nrow(x),250)
  d <- aggregate_prices(x,"Daily","Adjusted")
  check(paste(s,"close adjustment"),d$Close,x$Adjusted)
  old <- read.csv(file.path("data",paste0(s,"_prices.csv")))$SMA
  z <- add_indicators(d,20,50,14,"MA")
  check(paste(s,"Assignment 2 SMA"),z$ShortMA,old)
  check(paste(s,"signal vocabulary"),all(z$Signal%in%c("Buy","Sell","Hold")),TRUE)
  check(paste(s,"no signals during warm-up"),all(z$Signal[!z$Ready]=="Hold"),TRUE)
  w <- aggregate_prices(x,"Weekly","Close")
  check(paste(s,"weekly volume"),sum(w$Volume),sum(x$Volume))
  check(paste(s,"weekly last close"),tail(w$Close,1),tail(x$Close,1))
  mo <- aggregate_prices(x,"Monthly","Close")
  check(paste(s,"monthly rows"),nrow(mo),12)
  for(type in c("Candlestick","Line","Area")) {
    for(ov in list(character(0),c("MA"),c("RSI"),c("MACD"),c("MA","RSI","MACD"))) {
      b <- ggplot_build(make_chart(z,type,ov,TRUE,TRUE))
      stopifnot(length(b$data)>0)
    }
  }
  cat("PASS:",s,"three chart types and five overlay combinations build\n")
}
# Test server reactivity without a browser; avoid network by choosing snapshot.
shiny::testServer(server,{
  session$setInputs(symbol="AAPL",data_source="snapshot",date_range=as.Date(c("2025-01-01","2025-12-31")),
    time_frame="Daily",price_source="Adjusted",short_ma=20,long_ma=50,rsi_period=14,
    thresholds=c(30,70),strategy="MA",chart_type="Candlestick",overlays=c("MA","RSI","MACD"),
    show_signals=TRUE,show_hold=FALSE,reload=0)
  stopifnot(nrow(computed())==250)
  session$setInputs(time_frame="Monthly")
  stopifnot(nrow(computed())==12)
  session$setInputs(time_frame="Daily",date_range=as.Date(c("2025-04-01","2025-04-30")))
  stopifnot(all(format(computed()$Date,"%Y-%m")=="2025-04"))
  session$setInputs(overlays=character(0))
  stopifnot(inherits(plot_reactive(),"ggplot"))
})
cat("PASS: reactive source, timeframe, date and overlay tests\n")
cat("All dashboard tests passed.\n")
