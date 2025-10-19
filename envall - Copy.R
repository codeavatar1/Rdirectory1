#month and week inds
#yahoo week with Indicators no read from disk  final  good version 





library(quantmod)
library('stringr')
library('zoo')
library(dplyr)

e <- globalenv()
e.prod <- 1
if (e.prod) wd<-getwd()

myenv <- e
directory <- myenv$workDir


e$scriptDir <- paste(wd, "\\", sep = "")
source('envall.R', echo = FALSE)

if (!exists("foo", mode = "function")) source( 'myFUN.R', echo = FALSE)

getAllIndValues  <-function(ldf1)
{
  ldf <-as.data.frame(ldf1)
  m1 <- getOHLC(ldf)
  dfDIs <- getDIs(m1)
  keyDn <- getkeyReversalDn(m1)
  keyUp <- getkeyReversalUp(m1)
  pivots <- getAllPivots(m1)
  
  vols <- getVols(m1)
  TRs <- getTR(m1)
  NuTRs <- getTR1(m1)
  
  mfinal <- cbind(m1, dfDIs, keyDn, keyUp)
  mfinal <- cbind(mfinal, pivots)
  mfinal <- cbind(mfinal,TRs, NuTRs, vols)
  mfinal <-    as.data.frame(mfinal)
  return(mfinal) 
  
}

getXTSInds <-function(lxts)
{
  sma20 <- SMA(Cl(lxts), n = 20)
  rsi14 <- RSI(Cl(lxts), n = 14, maTyep = 1)
  atr <- ATR(HLC(lxts))
  dfIndCols <- as.data.frame(cbind(sma20, atr, rsi14))
  return(dfIndCols) 
  
  
}
symbolfile <- "symbol1.txt"
symbolslist <- read.csv(file = paste(myenv$tradestationOutDir,symbolfile, sep = ''))
symbolslist <- arrange(symbolslist, Ticker)
symbolslist <- distinct(symbolslist, Ticker)
Tsymbolslist <- t(symbolslist)
write.csv(symbolslist, file = paste(myenv$tradestationOutDir, symbolfile, sep = ''), row.names = FALSE)
#write.csv(Tsymbolslist, file = paste(myenv$tradestationOutDir, "tsymbols1.txt", sep = ''), row.names = FALSE)

mylist1 <- symbolslist$Ticker
print(rcnt <- nrow(symbolslist))
mylist1[0]

tickerStr <- ""
consodf <- data.frame()
consoMon <- data.frame()
consoWk <- data.frame()


listObj <-c()
for (i in 1:rcnt) {
  
  
  element1 <- as.character(mylist1[i])
  tickerStr <- paste(tickerStr, element1, sep = " ")
  listObj <-c(listObj, element1)
  element1wk <- paste(element1, "WK", sep = "")
  element1mnth <- paste(element1, "mnth", sep = "")
  element1inds <- paste(element1, "inds", sep = "")
  element1mnthinds <- paste(element1mnth, "inds", sep = "")
  element1wkinds <- paste(element1wk, "inds", sep = "")
  
  
  element1dup <- paste(element1, "DUP", sep = "")
  if (element1 == "GSPC") getSymbols("^GSPC", src = 'yahoo', from = '2018-01-01')
  else if (element1 == "VIX") getSymbols("^VIX", src = 'yahoo', from = '2018-01-01')
  else if (element1 == "IXIC") getSymbols("^IXIC", src = 'yahoo', from = '2018-01-01')
  else getSymbols(element1,src = 'yahoo', from = '2018-01-01')
  
  
  
  
  
  elename <- paste(element1, ".txt", sep = "")
  element1wkfnme <- paste(element1wk, ".txt", sep = "")
  element1wkindsfnme <- paste(element1wk, "inds.cxv", sep = "")
  element1mnthfnme <- paste(element1mnth, ".txt", sep = "")
  element1mnthindsfnme <- paste(element1mnth, "inds.csv", sep = "")
  element1indsfname <- paste(element1inds, ".csv", sep = "")
  
  consofname <- paste("consolidated", ".csv", sep = "")
  consomnfname <- paste("consolidated-mnth", ".csv", sep = "")
  consowkfname <- paste("consolidated-week", ".csv", sep = "")
  
  element1ticker <- eval(parse(text = element1))
  write.zoo(element1ticker, file = paste(myenv$dataDir, elename, sep = ''))
  element1dup <- element1ticker
  
  
  zobj <- element1dup
  df1 <- as.data.frame(coredata(zobj))
  colnames(df1) <- c("Open", "High", "Low", "Close", "Volume", "Adjusted")
  
  df1 <- mutate(df1, High = round(as.numeric(High), digits = 3), Low = round(as.numeric(Low), digits = 3))
  df1 <- mutate(df1, Close = round(as.numeric(Close), digits = 3), Open = round(as.numeric(Open), digits = 3))
  
  zobjnu <- xts(order.by = index(zobj), df1)
  dfDate <- as.data.frame(index(zobj))
  colnames(dfDate) <- c("Date")
  df3 <- mutate(dfDate, Date = str_replace_all(Date, "-", "/"))
  df3 <- mutate(df3, Date = format(as.Date(Date), "%m/%d/%Y"))
  df3$Time <- as.character(c("16:00"))
  dfInds <- getXTSInds(zobjnu)
  df3 <- cbind(df3, df1,dfInds)
  dfInds <-getAllIndValues(df3)
  df3 <-cbind(df3,dfInds)
  
  
  element1wk <- to.weekly(zobjnu)
  element1wkdf <- data.frame(index(element1wk), coredata(element1wk))
  dfInds <-getAllINdValues(element1wkdf)
  element1wkdf <-cbind(element1wkdf, dfInds)
  element1mnth <- to.monthly(zobjnu)
  element1mnthdf <- data.frame(index(element1mnth), coredata(element1mnth))
  dfInds <-getAllINdValues(element1mnthdf)
  element1mnthdfdf <-cbind(element1mnthdf, dfInds)
  
  
  write.zoo(element1wk, file = paste(myenv$dataDir, element1wkfnme, sep = ''))
  write.zoo(element1mnth, file = paste(myenv$dataDir, element1mnthfnme, sep = ''))
  write.csv(element1mnthdf, file = paste(myenv$dataDir,element1mnthindsfnme, sep = ''))
  write.csv(element1wkdf, file = paste(myenv$dataDir,element1wkindsfnme, sep = ''))
  readfname <- paste(mylist1[i], ".txt", sep = "")
  writefname <- paste(mylist1[i], "TS.txt", sep = "")
  
  
  
  write.csv(df3, file = paste(myenv$dataDir, writefname, sep = ''), row.names = FALSE)
  
  
  #processTickers(element1ticker, elementname = element1)
  #######
  
  #mfinal <- cbind(df3$Date, df3$Time, m1, dfDIs, keyDn, keyUp)
  mfinal <- cbind(df3$Date, df3$Time, m1, dfDIs, keyDn, keyUp)
  mfinal <- cbind(mfinal, pivots)
  
  mfinal <- cbind(mfinal, dfIndCols)
  #element1indsfname
  mfinal <- cbind(mfinal, NuTRs, vols)
  mfinalrcnt <- nrow(mfinal)
  nrowmnth <- nrow(element1mnth)
  nrowwk <- nrow(element1wk)
  
  lasttworows <-data.frame()
  lasttworows <- mfinal[(mfinalrcnt - 1):mfinalrcnt,]
  
  
  list2 <- rep(element1,2) 
  
  X <- data.frame(symbol1 =list2 )
  lasttworows<-cbind(X,lasttworows)
  
  consodf <- rbind(consodf, lasttworows)
  ##Repeat above stpes ofr month 
  lasttworows <- data.frame()
  lasttworows <- element1mnthdf[(nrowmnth - 1):nrowmnth,]
  singledf <- as.vector(lasttworows[, 3])
  singledf <- append(singledf, lasttworows[, 4])
  singledf <- append(singledf, lasttworows[,5])
  print(singledf)
  
  
  Fx <- ecdf(singledf)
  lasttworows <-mutate(lasttworows,PCT = Fx(zobjnu.Close ))
  
  list2 <- rep(element1, 2)
  
  X <- data.frame(symbol1 = list2)
  lasttworows <- cbind(X, lasttworows)
  
  consoMon <- rbind(consoMon,lasttworows)
  
  
  ###repeat for week object 
  lasttworows <- data.frame()
  lasttworows <- element1wkdf[(nrowwk - 1):nrowwk,]
  
  
  list2 <- rep(element1, 2)
  
  X <- data.frame(symbol1 = list2)
  lasttworows <- cbind(X, lasttworows)
  
  consoWk <- rbind(consoWk, lasttworows)
  
  write.csv(mfinal, file = paste(myenv$dataDir, element1indsfname, sep = ''))
  
  
  
}


####
write.csv(consodf, file = paste(myenv$dataDir, consofname, sep = ''))

write.csv(consoMon, file = paste(myenv$dataDir, consomnfname, sep = ''))
write.csv(consoWk, file = paste(myenv$dataDir, consowkfname, sep = ''))



getAllIndValues  <-function(ldf)
{
  ldf <-as.data.frame(ldf)
  m1 <- getOHLC(dfInds)
  dfDIs <- getDIs(m1)
  keyDn <- getkeyReversalDn(m1)
  keyUp <- getkeyReversalUp(m1)
  pivots <- getAllPivots(m1)
  
  vols <- getVols(m1)
  TRs <- getTR(m1)
  NuTRs <- getTR1(m1)
  
  mfinal <- cbind(m1, dfDIs, keyDn, keyUp)
  mfinal <- cbind(mfinal, pivots)
  mfinal <- cbind(mfinal,TRs, NuTRs, vols)
  mfinal <-    as.data.frame(mfinal)
  return(mfinal) 
  
}

getXTSInds <-function(lxts)
{
  sma20 <- SMA(Cl(lxts), n = 20)
  rsi14 <- RSI(Cl(lxts), n = 14, maTyep = 1)
  atr <- ATR(HLC(lxts))
  dfIndCols <- as.data.frame(cbind(sma20, atr, rsi14))
  return(dfIndCols) 
  
  
}