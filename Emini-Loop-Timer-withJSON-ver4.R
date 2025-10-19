#add thsi lien t over5   df1 <-  dataframes_list[[active_key]]
library('jsonlite')

library(quantmod)
library('stringr')
library('zoo')
library(dplyr)
rm(list=ls())
dataframes_list <- list()
actives_list <- list()
sink('sinkver4.txt')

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
  
  actives_list <<- c(actives_list, value)
  URL <-paste0('http://localhost:8080/es/getquotes?symbol=',value)
  dataJS <- fromJSON(URL)
  print(paste("in for loop dataJS###",nrow(dataJS)))
  key <-paste0("dataframe_", value)
  print("processing before assign function ")
  dataframes_list[[key]] <<- dataJS  
}




df_name <- paste0("df","empty")
activeJS <- fromJSON('http://localhost:8080/api/getActives?active=Y')
for (i in 1:nrow(activeJS)) {
  
  str1 <-as.character(activeJS[i, c('symbol')])
  print(paste("str1 is", str1))
    my_function(str1)
    value <- str1
  URL <-paste0('http://localhost:8080/es/getquotes?symbol=',value)
  dataJS <- fromJSON(URL)
  print(paste("in for loop dataJS###",nrow(dataJS)))
  key <-paste0("dataframe_", value)
  print("processing before assign function ")
  dataframes_list[[key]] <<- dataJS
  df_name <- paste0("df",value)
      assign(df_name,dataJS)   
  print(paste("in for loop df_name###",nrow(df_name)))
}
my_function(as.character(".INX"))
my_function(as.character("ESZ24"))
dateExt <- str_c(Sys.Date())
timehrs <- as.numeric(format(Sys.time(), "%H"))

while (timehrs < 15) {
  print(paste("before while timehrs---", timehrs))
  timehrs <- as.numeric(format(Sys.time(), "%H"))
  timemins <- as.numeric(format(Sys.time(), "%M"))
  print(timemins)
  URL <- 'http://localhost:8080/es/getcurrentquotes'
  currentQuotes <- fromJSON(URL)
  
  for (i in 1:length(actives_list)) {
    active_symbol <- actives_list[[i]]
    filtered_rows <- filter(currentQuotes, symbol == active_symbol)
    df_name <- paste0("df", active_symbol)
    
    tryCatch({
      # Your code here
      if (exists(df_name)) {
        df_name1 <- get(df_name)
        #        temp_df <-get(paste("df",active_symbol))
        temp_df <-get(df_name)
        temp_df <- bind_rows(temp_df, filtered_rows)
        assign(df_name, temp_df)  # Reassign the updated dataframe
        print(paste("temp_df", nrow(temp_df)))
        colnames(df_name1) <- colnames(currentQuotes)
        df <- temp_df
        print(paste("Accessing dataframe:", df_name))
      } else {
        print(paste("Dataframe not found:", df_name))
      
    }
    }, error = function(e) {
      print(e)
    })
    
    
    
    
    #write.csv(df, "esz24.txt")
    
    if ((timehrs == 8 && timemins > 30) || (timehrs >= 9)) {
      if (active_symbol == "ESZ24") {
        next
      }
    } else {
      print(paste("came in else====", active_symbol))
      if (active_symbol != "ESZ24") {
        next
      }
    }
    
    write_symbol <- active_symbol
    datajs <- df
    df <- as.data.frame(datajs)
    dfPrice <- as.data.frame(df[, c('price', 'lastTradeTimeStr')])
    nrow(dfPrice)
    colnames(dfPrice) <- c('price', 'lastTradeTime')
    df2 <- mutate(dfPrice, DateTime = lastTradeTime)
    df2 <- mutate(df2, Open = price, High = price, Low = price, Close = price)
    dfData <- df2[, c('Open', 'High', 'Low', 'Close')]
    nrow(df2)
    
    df2Index <- as.POSIXct(df2$DateTime, format = "%m/%d/%Y %H:%M:%S")
    df2_xts <- xts(x = dfData, order.by = df2Index)
    print(str(df2_xts))
    
    file_name <- paste(active_symbol, "10")
    gspc10 <- to.minutes10(df2_xts)
    fname <- paste(myenv$tradestationOutDir, file_name, "-10-JSON-", dateExt, ".txt", sep = "")
    print(fname)
    write.zoo(gspc10, fname)
    file_name <- paste(active_symbol, "15")
    gspc15 <- to.minutes15(df2_xts)
    fname <- paste(myenv$tradestationOutDir, file_name, "-15-JSON-", dateExt, ".txt", sep = "")
    write.zoo(gspc15, fname)
    file_name <- paste(active_symbol, "30")
    gspc30 <- to.minutes30(df2_xts)
    fname <- paste(myenv$tradestationOutDir, file_name, "-30-JSON-", dateExt, ".txt", sep = "")
    write.zoo(gspc30, fname)
    file_name <- paste(active_symbol, "60")
    gspc60 <- to.hourly(df2_xts)
    fname <- paste(myenv$tradestationOutDir, file_name, "-60-JSON-", dateExt, ".txt", sep = "")
    write.zoo(gspc60, fname)
  }
  
  timehrs <- as.numeric(format(Sys.time(), "%H"))
  Sys.sleep(21)
}

sink()
