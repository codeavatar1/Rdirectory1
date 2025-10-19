#fffffbuy sell list 
#install.packages('lubridate')
library(lubridate)
library(quantmod)
library('stringr')
library('zoo')
library(dplyr)
sink('sinkxy.txt')
e <- globalenv()
e.prod <- 0
if (e.prod)wd <-"C:\\Users\\bvh89\\scripts\\"
wd<-getwd()


myenv <- e
direcftfory <- myenv$workDir
e$scriptDir <- paste(wd, "\\", sep = "")
source(paste(e$scriptDir,"envall.R" , sep =""), echo = FALSE)

if (!exists("foo", mode = "function")) source(paste(e$scriptDir, 'myFUN.R', sep ="") ,echo = FALSE)




  buyitemfile<- "buyitemfile.csv"
dfBuyItem <- read.csv(file = paste(myenv$dataDir,buyitemfile, sep = ''))
  print(paste(myenv$dataDir, buyitemfile, sep = ''))
  
  consojoined <- read.csv(file = paste(myenv$dataDir,"conso-joined.csv", sep = ''))
  #consojoined <- dplyr::mutate(consojoined, Date.x=as.Date(Date.x))
    yesterday_date <- as.Date(Sys.time()) - days(1)
  print(yesterday_date)
  
  #dfFilter <- dplyr::filter(consojoined, round(PCT, 2) == 0.83, Date.x == yesterday_date)
  #FInd all buy items
    dfFilter <- dplyr::filter(consojoined, (round(PCT, 2) == 0.33 & X %% 2 == 0))
  
    dfFilter <- dplyr::filter(dfFilter, (abs(DIn.x) > 0|DIp.x >0) & (keyUp.x > 0 |round(ProbRet.x,2)<0.30))
  nrow(dfFilter)
  #FInd all sell items
  dfBuy <- dplyr::filter(consojoined, (round(PCT, 2) == 0.83 & X %% 2 == 0))
  
  dfBuy <- dplyr::filter(dfBuy, (abs(DIp.x) > 0 |abs(DIn.x)>0)& (keyDn.x > 0|round(ProbRet.x,2)>0.80))
  nrow(dfBuy)
    #dfFilter <-rbind(dfFilter, dfBuy)
  dfFilter <-dplyr::bind_rows(dfBuyItem, dfFilter, dfBuy)
  
  write.csv(dfFilter, file = paste(myenv$dataDir,buyitemfile , sep = ''), row.names = FALSE)
  
  
  

  sink()
