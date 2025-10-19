#TImer Json version run at 30 seconds sec second interval .# #(04/20/2024 07:29:27)
#df2 <- mutate(df2, Time = str_sub(DateTime, 12, 19))
#df2 <-mutate(df2, DateTime =paste(Date,Time,sep=" "))
#df2 <- mutate(df2, Date = str_sub(DateTime, 1, 10))
#df2Index <- as.POSIXlt(df2$DateTime,format = c("%m/%d/%Y %H:%M:%S"))
#df2Index <- as.POSIXlt(df2[,c('DateTime')],format = c("%m/%d/%Y %H:%M:%S"))
library('jsonlite')

library(quantmod)
library('stringr')
library('zoo')
library(dplyr)
rm(list=ls())
sink('sinkxy.txt')
e <- globalenv()
e.prod <- 0
if (e.prod) setwd('C:\\Users\\bvh8924\\Scripts\\')
wd <- getwd()
myenv <- e
directory <- myenv$workDir


e$scriptDir <- paste(wd, "\\", sep = "")
source(paste(e$scriptDir, 'envall.R', sep = ""), echo = FALSE)

if (!exists("foo", mode = "function")) source(paste(e$prodDir, 'myFUN.R', sep = ''), echo = FALSE)
#activesjs <- fromJSON('http://localhost:8080/multiquote/api/symbol/')

dateExt <- str_c(Sys.Date())
dateExt <- str_c(Sys.Date())
timehrs <- as.numeric(4)

while (timehrs < 15) { 
  
#datajs <- fromJSON('http://localhost:8080/es/getquotes?symbol=ESM24')
  timehrs <- as.numeric(format(Sys.time(), "%H"))
    timemins <- as.numeric(format(Sys.time(), "%M"))  
    print(timemins)
    URL <-'http://localhost:8080/es/getquotes?symbol=ESZ24'
  
  if((timehrs==8 &&timemins >30)|(timehrs >=9))URL <-'http://localhost:8080/es/getquotes?symbol=.INX'
    
datajs <- fromJSON(URL)
df1 <- as.data.frame(datajs)
dfPrice <- as.data.frame(df1[,c('price','lastTradeTimeStr')])
nrow(dfPrice)
colnames(dfPrice)<-c('price','lastTradeTime')
df2 <- mutate(dfPrice,DateTime=lastTradeTime)



df2 <- mutate(df2, Open =price, High=price, Low=price, Close=price)
dfData <- df2[, c('Open', 'High', 'Low', 'Close')]

  nrow(df2)
  
  df2Index <- as.POSIXct(df2$DateTime, format = "%m/%d/%Y %H:%M:%S")
  df2_xts <- xts(x = dfData, order.by = df2Index)
  print(nrow(df2_xts))
  str(df2_xts)
  print(nrow(df2_xts))
  gspc10 <- to.minutes10(df2_xts)
  fname <- paste(myenv$tradestationOutDir,"gspc10", "-10-JSON-", dateExt, ".txt", sep = "")
  write.zoo(gspc10,fname)
  gspc15 <- to.minutes15(df2_xts)
  fname <- paste(myenv$tradestationOutDir,"gspc15", "-15-JSON-", dateExt, ".txt", sep = "")
  write.zoo(gspc15,fname)
  gspc30 <- to.minutes30(df2_xts)
  fname <- paste(myenv$tradestationOutDir, "GSPC30","-30-JSON-", dateExt, ".txt", sep = "")
  write.zoo(gspc30,fname)
  gspc60 <- to.hourly(df2_xts)
  fname <-paste(myenv$tradestationOutDir,"GSPC60" , "-60-JSON-", dateExt, ".txt", sep = "")
  write.zoo(gspc60,fname)  
  
  print(nrow(gspc15))
  
nrow(df2Index)


print(df2[1:2,c('DateTime')])
print(colnames(df2))
Sys.sleep(30)
timehrs <- as.numeric(format(Sys.time(), "%H"))
#timehrs <- as.numeric(20)
}
sink()
