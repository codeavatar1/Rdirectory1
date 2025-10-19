    #TImer Json version run at 30 seconds sec second interval .





library('jsonlite')



library(quantmod)
library('stringr')
library('zoo')
library(dplyr)

e <- globalenv()
e.prod <- 1
if (e.prod) setwd('C:\\Users\\bvh8924\\Scripts\\')
wd <- getwd()
myenv <- e
directory <- myenv$workDir


e$scriptDir <- paste(wd, "\\", sep = "")
source(paste(e$scriptDir, 'envall.R', sep = ""), echo = FALSE)

if (!exists("foo", mode = "function")) source(paste(e$prodDir, 'myFUN.R', sep = ''), echo = FALSE)
activesjs <- fromJSON('http://localhost:8080/multiquote/api/symbol/')
activesjs <- filter(activesjs, active == "Y")
dateExt <- str_c(Sys.Date())
timehrs <- as.numeric(8)

while (timehrs < 15) { 
noofactives <- nrow(activesjs)
for (i in 1:noofactives){


    urlStr <- 'http://localhost:8080/multiquote/api/getquotes?symbol='
    ticker1 <- activesjs$symbol[i]
    ticker1 <-str_trim(ticker1)
    if (ticker1 =="^GSPC") ticker1 <-"GSPC"
urlStr <- paste(urlStr,ticker1 , sep ="")
print(urlStr)
datajs <- fromJSON(urlStr)

#datajs <- fromJSON('http://localhost:8080/api/getquotes?symbol=GSPC')

#datajs <- fromJSON('http://localhost:8080/multiquote/api/getquotes?symbol=GSPC')


df1 <- as.data.frame(datajs)
dfPrice <- as.data.frame(df1[,c('price','dayHigh','dayLow')])
colnames(dfPrice)<-c('price','dayHigh','dayLow')

dfPrice <- mutate(dfPrice, Open = lag(price))

dfPrice <- mutate(dfPrice, Low = ifelse( dayLow< lag(dayLow),dayLow,price))


dfPrice <- mutate(dfPrice, High = ifelse(dayHigh > lag(dayHigh), dayHigh,price))

dfPrice <- mutate(dfPrice, Close = price)
dfData <- dfPrice[, c('Open', 'High', 'Low', 'Close')]
df2 <-as.data.frame(datajs)
df2 <- mutate(df2, lastTradeTime1 = lastTradeTime)
locT<- str_locate(df2[1, c('lastTradeTime')], "T")
df2 <- mutate(df2, Date = str_sub(lastTradeTime1, 1, 10))

df2 <- mutate(df2, Time = str_sub(lastTradeTime, 12, 19))
df2 <-mutate(df2, DateTime =paste(Date,Time,sep=" "))

df2Index <- as.POSIXlt(df2[, c('DateTime')], format = c("%Y-%m-%d %H:%M:%S"))

nrow(dfPrice)

ticker1XTS <- xts(order.by = df2Index, dfData)
    x5 <- to.minutes5(ticker1XTS)
    print("Before ticker1 value")
    print(ticker1)
e    if (ticker1 == "GSPC") {
        
        
        gspc15 <- to.minutes15(ticker1XTS)
        fname <- paste(myenv$tradestationOutDir,ticker1, "-15-JSON-", dateExt, ".txt", sep = "")
        
        write.zoo(gspc15,fname )
        gspc30 <- to.minutes30(ticker1XTS)
        fname <- paste(myenv$tradestationOutDir, ticker1,"-30-JSON-", dateExt, ".txt", sep = "")
        write.zoo(gspc30,fname)
        gspc60 <- to.hourly(ticker1XTS)
        fname <-paste(myenv$tradestationOutDir, ticker1, "-60-JSON-", dateExt, ".txt", sep = "")
        write.zoo(gspc60,fname)
        
        
        
    }
aapldf <- as.data.frame(coredata(x5))
colnames(aapldf) <- c('Open', 'High', 'Low', 'Close')
aaplIndex <- as.data.frame(index(x5))
colnames(aaplIndex) <-c('DateTime')

    aapldf <- cbind(aaplIndex, aapldf)
    
fname <-paste(ticker1,dateExt,"-json.txt", sep ="" )


    write.csv(aapldf, file = paste(myenv$tradestationOutDir, fname, sep = ''))
    


format(aaplIndex, usetz = TRUE, tz = "Etc/GMT-6")
}
Sys.sleep(30)
    timehrs <- as.numeric(format(Sys.time(), "%H"))
    #timehrs <- as.numeric(20)
}