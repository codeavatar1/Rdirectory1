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
dataframes_list <- list()

actives_list <- list()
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


my_function <- function(value) {
  value <-as.character(value)
  #actives_list<-append(actives_list, list(value))
  actives_list <<- c(actives_list, value)
  
  # Your function logic here
  URL <-paste0('http://localhost:8080/es/getquotes?symbol=',value)
  dataJS <- fromJSON(URL)
  key <-paste0("dataframe_", value)
  
  dataframes_list[[key]] <<- dataJS
  
}
activeJS <- fromJSON('http://localhost:8080/api/getActives?active=Y')

for (i in 1:nrow(activeJS)) {
  
  str1 <-as.character(activeJS[i, c('symbol')])
  
  my_function(str1)
}
  my_function(as.character('.INX'))
  my_function(as.character('ESZ24'))




#df1 <-  as.data.frame(dataframes_list["dataframe_ESZ24"])
  print(actives_list)
  actives_list[[1]]
  actives_list[[2]]
  actives_list[[3]]

dateExt <- str_c(Sys.Date())
dateExt <- str_c(Sys.Date())
timehrs <- as.numeric(4)

for (i in 1:length(actives_list)) {
  active_symbol <-actives_list[[i]]
  df_name <- paste0("df", active_symbol)
  active_key <-paste0("dataframe_",active_symbol)
  print("processing active_key")
  print(active_key)
  df1 <-  dataframes_list[[active_key]]
  print("processing df1")
  print(nrow(df1))
  print("processing before assign function ")
  assign(df_name,df1)   # Create empty dataframe
  
}
while (timehrs < 15) { 
  timehrs <- as.numeric(format(Sys.time(), "%H"))
  timemins <- as.numeric(format(Sys.time(), "%M"))  
  print(timemins)
  URL <-'http://localhost:8080/es/getcurrentquotes'
  currentQuotes <- fromJSON(URL)
  dataframeslocal_list <- list()
  
  for (i in 1:length(actives_list)) {
    print(actives_list[[i]])
    active_symbol <-actives_list[[i]]
    
  filtered_rows <- filter(currentQuotes,symbol == active_symbol)
  print("processing filtered_rows")
  print(nrow(filtered_rows))
  
  active_key <-paste0("dataframe_",active_symbol)
  print("processing active_key")
  print(active_key)
  df_name <- paste0("df",active_symbol )
  temp_df <- get(df_name)  # Retrieve the dataframe
  temp_df <- rbind(temp_df,  filtered_rows)  # Add new row
  assign(df_name, temp_df)  # Reassign the updated dataframe
  df1 <-  dataframes_list[[active_key]]
  print("processing df1")
  print(nrow(df1))
  df_bind <- bind_rows(df1, filtered_rows)
  print("processing df_bind")
  print(nrow(df_bind))
  print("before reassign")
  if (!exists("dataframes_list",envir = .GlobalEnv)) {
    stop("dataframes_list does not exist")
  }
  tryCatch({
    # Your code here
    dataframeslocal_list[[active_key]] <<- df_bind
    #dataframes_list[[active_key]] <<- df_bind
  }, error = function(e) {
    print(e)
  })
  
  
  
  
  
  print("after  reassign")
  df <-df_bind
    colnames(df) <-colnames(currentQuotes)
  
  }
  write.csv(df,"esz24.txt")
  if((timehrs==8 &&timemins >30)|(timehrs >=9))URL <-'http://localhost:8080/es/getquotes?symbol=INX'
  
  datajs <-df
  df <- as.data.frame(datajs)
  dfPrice <- as.data.frame(df[,c('price','lastTradeTimeStr')])
  nrow(dfPrice)
  colnames(dfPrice)<-c('price','lastTradeTime')
  df2 <- mutate(dfPrice,DateTime=lastTradeTime)
  
  df2 <- mutate(df2, Open =price, High=price, Low=price, Close=price)
  dfData <- df2[, c('Open', 'High', 'Low', 'Close')]
  
  nrow(df2)
  
  df2Index <- as.POSIXct(df2$DateTime, format = "%m/%d/%Y %H:%M:%S")
  df2_xts <- xts(x = dfData, order.by = df2Index)
  
  str(df2_xts)
  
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
  Sys.sleep(21)
  timehrs <- as.numeric(format(Sys.time(), "%H"))
  #timehrs <- as.numeric(20)
}
sink()

