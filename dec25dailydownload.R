#Externla month and week indicators  new  July November for quarterly  2022 nov 2023
#yahFoo week with Indicators no read from disk  final  good version 
#install.packages(c("quantmod", "xts", "stringr", "lubridate"))
library(quantmod)
library('stringr')
library('zoo')
library(dplyr)
library("lubridate")
e <- globalenv()
e.prod <-0 		
wd <- getwd()
#if (e.prod)wd <-"C:\\Users\\bvh89\\OneDrive\\Documents\\directory1"

myenv <- e
directory <- myenv$workDir


e$scriptDir <- normalizePath(wd, winslash = "/", mustWork = FALSE)
env_file <- file.path(e$scriptDir, "envall.R")
if (!file.exists(env_file)) {
  stop(sprintf("envall.R not found at %s\nWorking dir: %s\nFiles: %s",
               env_file, wd, paste(list.files(wd), collapse = ", ")))
}
source(env_file, echo = FALSE)

if (!exists("foo", mode = "function")) source(paste(e$scriptDir, 'myfun-dplyr.R', sep ="") ,echo = FALSE)
dateExt <- str_c(Sys.Date())

getAllIndValues <-function(ldf1)
{
  
  
  ldf <-ldf1
  m1 <- getOHLC(ldf)
  
  nrowm1  <-nrow(m1)
  dfDIs <- getDIs(m1)
  #get keyReversl for High and low
  nuldf <- getkeyReversalDnAndUp(ldf)
      keyDn =nuldf$keyHighDn 
    keyUp =nuldf$keyLowUp  
  pivots <- getAllPivots(m1)
  mfinal <- cbind(dfDIs, keyDn, keyUp, pivots)
  
  
  #if (nrowm1 >20){
  
  vols <- getVols(m1)
  #TRs <- getTR(m1)
  NuTRs <- getTR1(m1)
  
  #mfinal <- cbind(mfinal,TRs, NuTRs, vols)
  
  mfinal <- cbind(mfinal, NuTRs, vols)
  print("after-bind")
  #}
  
  mfinal <-    as.data.frame(mfinal)
  return(mfinal) 
  
}


symbolfile <- "symbol1.txt"
print(paste(myenv$dataDir, symbolfile, sep = ''))
symbolslist <- read.csv(file = paste(myenv$dataDir,symbolfile, sep = ''))
symbolslist <- arrange(symbolslist, Ticker)
symbolslist <- distinct(symbolslist, Ticker)
Tsymbolslist <- t(symbolslist)
write.csv(symbolslist, file = paste(myenv$dataDir, symbolfile, sep = ''), row.names = FALSE)
#write.csv(Tsymbolslist, file = paste(myenv$tradestationOutDir, "tsymbols1.txt", sep = ''), row.names = FALSE)

mylist1 <- symbolslist$Ticker

mylist1[0]

tickerStr <- ""
consodf <- data.frame()
consoMon <- data.frame()
consoQrtr <- data.frame()
consoWk <- data.frame()


listObj <- c()
print(rcnt <- nrow(symbolslist))
for (i in 1:rcnt) 
{
  tryCatch({
    element1 <- as.character(mylist1[i])
  tickerStr <- paste(tickerStr, element1, sep = " ")
  listObj <-c(listObj, element1)
  element1wk <- paste(element1, "WK", sep = "")
  element1mnth <- paste(element1, "mnth", sep = "")
  element1qrtr <- paste(element1, "qrtr", sep = "")
  
  element1inds <- paste(element1, "inds", sep = "")
  element1mnthinds <- paste(element1mnth, "inds", sep = "")
  element1qrtrinds <- paste(element1qrtr, "inds", sep = "")
  element1wkinds <- paste(element1wk, "inds", sep = "")
  
  element1dup <- paste(element1, "DUP", sep = "")
  print(element1)
  if (element1 == "GSPC") getSymbols("^GSPC", src = 'yahoo', from = '2023-01-01')
  else if (element1 == "VIX") getSymbols("^VIX", src = 'yahoo', from = '2023/-01-01')
  else if (element1 == "IXIC") getSymbols("^IXIC", src = 'yahoo', from = '2023-01-01')
  else if (element1 == "DJI") getSymbols("^DJI", src = 'yahoo', from = '2023-01-01')
  else getSymbols(element1,src = 'yahoo', from = '2023-01-01')
  
    element1_lower <- tolower(element1)          # or stringr::str_to_lower(element1)

  # use dedicated filename vars (avoid reusing element1wk/element1mnth later)
  elename <- paste0(element1_lower, ".txt")
  element1wkfnme <- paste0(element1_lower, "wk.txt")
  element1wkindsfnme <- paste0(element1_lower, "wk_inds.csv")
  element1mnthfnme <- paste0(element1_lower, "mnth.txt")
  element1mnthindsfnme <- paste0(element1_lower, "mnth_inds.csv")
  element1qrtrfnme <- paste0(element1_lower, "qrtr.txt")
  element1qrtrindsfnme <- paste0(element1_lower, "qrtr_inds.csv")
  element1indsfname <- paste0(element1_lower, "inds.csv")
  
  consofname <- paste("consolidated", ".csv", sep = "")
  consoqrfname <- paste("consolidated-qrtr", ".csv", sep = "")
  consomnfname <- paste("consolidated-mnth", ".csv", sep = "")
  consowkfname <- paste("consolidated-week", ".csv", sep = "")
  
  element1ticker <- eval(parse(text = element1))
  element1ticker <- na.locf(na.locf(element1ticker, na.rm = FALSE), fromLast = TRUE, na.rm = FALSE)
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
  
  readfname <- paste(mylist1[i], ".txt", sep = "")
  df3 <- cbind(df3, df1)
  writefname <- paste(mylist1[i], "TS.txt", sep = "")
  
  write.csv(df3, file = paste(myenv$dataDir, writefname, sep = ''), row.names = FALSE)
  
  
  
  print("function in")
  dfInds <- getAllIndValues(df3)
      print("
            after")
  
  df3 <- cbind(df3, dfInds)
dfInds <- getXTSInds(zobjnu)  
df3 <- cbind(df3, dfInds)
  element1wk <- to.weekly(zobjnu)
  element1wkdf <- data.frame('date'=index(element1wk), coredata(element1wk))
  write.csv(element1wkdf, file = paste(myenv$dataDir, element1wkfnme, sep = ''))
  element1wkdf <- rename(element1wkdf, c(Open = zobjnu.Open, High = zobjnu.High, Low = zobjnu.Low, Close = zobjnu.Close, Volume = zobjnu.Volume, Adjusted = zobjnu.Adjusted))
  dfInds <- getAllIndValues(element1wkdf)
  element1wkdf <- cbind(element1wkdf, dfInds)
  dfInds <- getXTSInds(element1wk)
  element1wkdf <-cbind(element1wkdf, dfInds)
  #month  process
  element1mnth <- to.monthly(zobjnu)
  
  element1mnthdf <- data.frame('Date'=index(element1mnth), coredata(element1mnth))
  element1mnthdf <- rename(element1mnthdf, c(Open = zobjnu.Open, High = zobjnu.High, Low = zobjnu.Low, Close = zobjnu.Close, Volume = zobjnu.Volume, Adjusted = zobjnu.Adjusted))
  dfInds <- getAllIndValues(element1mnthdf)
  element1mnthdf <- cbind(element1mnthdf, dfInds)
  dfInds <- getXTSInds(element1mnth)
  element1mnthdf <- cbind(element1mnthdf, dfInds)
  #Quarter  process
  element1qrtr <- to.quarterly(zobjnu)
  
  element1qrtrdf <- data.frame('Date'=index(element1qrtr), coredata(element1qrtr))
  element1qrtrdf <- rename(element1qrtrdf, c(Open = zobjnu.Open, High = zobjnu.High, Low = zobjnu.Low, Close = zobjnu.Close, Volume = zobjnu.Volume, Adjusted = zobjnu.Adjusted))
  #dfInds <- getAllIndValues(element1qrtrdf)
  #element1qrtrdf <- cbind(element1qrtrdf, dfInds)
  #dfInds <- getXTSInds(element1qrtr)
  #element1qrtrdf <- cbind(element1qrtrdf, dfInds)
  
  write.zoo(element1wk, file = paste(myenv$dataDir, element1wkfnme, sep = ''))
  write.zoo(element1mnth, file = paste(myenv$dataDir, element1mnthfnme, sep = ''))
  write.zoo(element1qrtr, file = paste(myenv$dataDir, element1qrtrfnme, sep = ''))
  write.csv(element1mnthdf, file = paste(myenv$dataDir,element1mnthindsfnme, sep = ''))
  write.csv(element1wkdf, file = paste(myenv$dataDir,element1wkindsfnme, sep = ''))
  write.csv(element1qrtrdf, file = paste(myenv$dataDir,element1qrtrindsfnme, sep = ''))
  write.csv(df3, file = paste(myenv$dataDir,element1indsfname, sep = ''))
  
  #processTickers(element1ticker, elementname = element1)
  #######
  mfinal <-df3
  mfinalrcnt <- nrow(df3)
  nrowmnth <- nrow(element1mnth)
  nrowwk <- nrow(element1wk)
  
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
  lasttworows <-mutate(lasttworows,PCT = Fx(Close ))
  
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
  
  }, error = function(e) {
    print(paste("Error processing", element1, ":", conditionMessage(e)))
  })
}


####
####


write.csv(consodf, file = paste(myenv$dataDir, consofname, sep = ''))

write.csv(consoMon, file = paste(myenv$dataDir, consomnfname, sep = ''))
write.csv(consoWk, file = paste(myenv$dataDir, consowkfname, sep = ''))

consodf <- mutate(consodf, SerialNo =row_number())

consoWk <- mutate(consoWk, SerialNo = row_number())

consoMon <- mutate(consoMon, SerialNo = row_number())
joined <- dplyr::inner_join(consodf, consoWk,by = "SerialNo")
#joined <- dplyr::inner_join(joined, consoMon, by = setNames("symbol1", "SerialNo"))
joined <- dplyr::inner_join(joined, consoMon, by ="SerialNo")
joinedfname <-paste(dateExt,"conso-joined.csv")
write.csv(joined, file = paste(myenv$dataDir, joinedfname, sep = ''))
source(paste(e$scriptDir,"filter-afterdownload.R" , sep =""), echo = FALSE)

nrow(joined)

