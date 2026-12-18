# AI assistance: ChatGPT drafted code and verification suggestions; see AI_Appendix.md.
# Run from Assignment5 using source("run_assignment5.R").
source("test_indicators.R")

load_stock <- function(symbol, from = "2025-01-01", to = "2025-12-31",
                       timeframe = "daily", price_source = "Adjusted") {
  timeframe <- match.arg(timeframe, c("daily","weekly","monthly"))
  price_source <- match.arg(price_source, c("Adjusted","Close","Open","High","Low"))
  x <- read.csv(file.path("data", paste0(symbol, "_prices.csv")))
  cols <- c("Date","Open","High","Low","Close","Volume","Adjusted")
  stopifnot(all(cols %in% names(x)))
  x$Date <- as.Date(x$Date)
  stopifnot(!anyNA(x$Date), !anyDuplicated(x$Date), all(diff(x$Date) > 0))
  stopifnot(all(vapply(x[cols[-1]], function(v) all(is.finite(v)), logical(1))))
  x <- x[x$Date >= as.Date(from) & x$Date <= as.Date(to), cols, drop = FALSE]
  if (!nrow(x)) stop("No observations match date range")
  if (timeframe != "daily") {
    group <- if (timeframe == "weekly") format(x$Date - (as.integer(format(x$Date,"%u")) - 1), "%Y-%m-%d") else format(x$Date,"%Y-%m")
    x <- do.call(rbind, lapply(split(x, group), function(z) data.frame(
      Date = tail(z$Date,1), Open = z$Open[1], High = max(z$High), Low = min(z$Low),
      Close = tail(z$Close,1), Volume = sum(z$Volume), Adjusted = tail(z$Adjusted,1))))
    rownames(x) <- NULL
  }
  x$Price <- x[[price_source]]
  x
}
pad <- function(v,n) c(rep(NA_real_,n-length(v)),v)
analyze <- function(x) {
  p <- x$Price; n <- length(p)
  x$SMA20 <- if(n >= 20) pad(sma(p,20),n) else rep(NA_real_,n)
  x$EMA12 <- ema(p,12); x$EMA26 <- ema(p,26)
  m <- macd(p,12,26,9)
  x$MACD <- m$macd_line; x$Signal <- m$signal_line; x$Histogram <- m$histogram
  x$SD20 <- x$RegressionSlope <- rep(NA_real_,n)
  if(n >= 20) for (i in 20:n) {
    x$SD20[i] <- stdev(p[(i-19):i])
    x$RegressionSlope[i] <- linreg(p[seq_len(i)],20,0)$slope
  }
  x$RSI14 <- rsi(p,14)
  s <- stoch_rsi(p,14,3,3)
  x$StochK <- pad(s$k_line,n); x$StochD <- pad(s$d_line,n)
  x$PriceCross <- crossover(p,x$SMA20)
  x$MACDCross <- crossover(x$MACD,x$Signal)
  x$MACDCrossunder <- crossunder(x$MACD,x$Signal)
  x$Screen <- !is.na(x$SMA20) & !is.na(x$RSI14) & p > x$SMA20 & x$RSI14 < 70
  x$Rule <- rep("Hold",n)
  ready <- !is.na(x$RSI14) & !is.na(x$SMA20)
  x$Rule[ready & x$MACDCross == "Up" & x$Screen] <- "Buy"
  x$Rule[ready & (x$MACDCrossunder | x$RSI14 > 70)] <- "Sell"
  x
}
symbols <- scan("data/portfolio.txt", what = character(), quiet = TRUE)
dir.create("results", showWarnings = FALSE)
all_results <- setNames(lapply(symbols,function(sym) analyze(load_stock(sym))),symbols)
summary_table <- do.call(rbind,lapply(symbols,function(sym) {
  z <- all_results[[sym]]
  write.csv(z,file.path("results",paste0(sym,"_indicators.csv")),row.names=FALSE)
  last <- tail(z,1)
  data.frame(Symbol=sym,Date=last$Date,Observations=nrow(z),Price=last$Price,
             SMA20=last$SMA20,EMA12=last$EMA12,EMA26=last$EMA26,MACD=last$MACD,
             Signal=last$Signal,Histogram=last$Histogram,SD20=last$SD20,
             RegressionSlope=last$RegressionSlope,RSI14=last$RSI14,
             StochK=last$StochK,StochD=last$StochD,Screen=last$Screen,
             Buy=sum(z$Rule=="Buy"),Sell=sum(z$Rule=="Sell"))
}))
write.csv(summary_table,"results/latest_summary.csv",row.names=FALSE)
print(summary_table,row.names=FALSE)
# Demonstrate independent date, timeframe, and source filters.
weekly <- analyze(load_stock("AAPL","2025-10-01","2025-12-31","weekly","Close"))
write.csv(weekly,"results/AAPL_weekly_close.csv",row.names=FALSE)
cat("Weekly AAPL close rows:",nrow(weekly),"\n")
# Reconcile the original Assignment 2 SMA values against our implementation.
for(sym in symbols) {
  old <- read.csv(file.path("data",paste0(sym,"_prices.csv")))$SMA
  stopifnot(isTRUE(all.equal(old,all_results[[sym]]$SMA20,tolerance=1e-8)))
  cat("PASS: Assignment 2 SMA reconciliation for",sym,"\n")
}
png("results/AAPL_indicators.png",width=1200,height=1150,res=130)
par(mfrow=c(3,1),mar=c(4,4,3,1))
a <- all_results[["AAPL"]]
plot(a$Date,a$Price,type="l",col="#274957",xlab="Date",ylab="Adjusted USD",main="AAPL price and moving averages")
lines(a$Date,a$SMA20,col="#dd663f",lwd=2); lines(a$Date,a$EMA12,col="#268c82")
legend("topleft",c("Price","SMA20","EMA12"),col=c("#274957","#dd663f","#268c82"),lty=1,bty="n")
plot(a$Date,a$MACD,type="l",col="#274957",xlab="Date",ylab="USD",main="MACD and signal")
lines(a$Date,a$Signal,col="#dd663f"); abline(h=0,lty=2)
plot(a$Date,a$RSI14,type="l",ylim=c(0,100),col="#274957",xlab="Date",ylab="RSI",main="Wilder RSI (14)")
abline(h=c(30,70),lty=2,col="#dd663f")
dev.off()
writeLines(capture.output(sessionInfo()),"results/session_info.txt")
cat("Analysis complete. Outputs saved in results/.\n")
