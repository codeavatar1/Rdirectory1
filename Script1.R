library('xts')
library('NLP')



library('stringr')

e <- globalenv()
#myenv <- get("myenv")
myenv <- e
directory <- myenv$workDir

fname <- myenv$processFile

ds <- read.csv(file = fname, header = TRUE)
ds$DateTime <- paste(ds$Date, ds$Time, sep = ' ')
mdata <- as.matrix(ds[, c('Open', 'High', 'Low', 'Close')])


rowIndex <- as.POSIXlt(ds$DateTime, tz = "", format = "%m/%d/%Y %H:%M")
ts1 <- xts(mdata, order.by = rowIndex)
dataPeriod <- c(periodicity(ts1))

print(dataPeriod$scale)
if(dataPeriod$scale =='daily')print("daily period *****")




    

if (dataPeriod$scale == "minute") {
    ts5 <- to.minutes5(ts1)
    ts10 <- to.minutes10(ts1)
    ts15 <- to.minutes15(ts1)

    #tts10 <- to.period(ts1, 'minutes', 10)
    #Write 15min file
    xts15 <- as.xts(ts15)
    dts15 <- as.data.frame(xts15)
    colnames(dts15) <- c('Open', 'High', 'Low', 'Close')
    dts15$DateTime <- data.frame('DateTime' = index(xts15))

    #Write 10min file
    xts10 <- as.xts(ts10)
    dts10 <- as.data.frame(ts10)
    colnames(dts10) <- c('Open', 'High', 'Low', 'Close')
    dts10$DateTime <- data.frame('DateTime' = index(xts10))


    #Write 5min file
    xts5 <- as.xts(ts5)
    dts5 <- as.data.frame(ts5)
    colnames(dts5) <- c('Open', 'High', 'Low', 'Close')
    dts5$DateTime <- data.frame('DateTime' = index(xts5))

    ##add elements to dataframe.
    myList <- list(dts15, dts10, dts5)
    myenv$myList <- myList







} else if (dataPeriod$scale == 'daily') {
    print('periodicity is daily ****')

    xts1 <- as.xts(ts1)
    xtsweekly <- to.weekly(ts1)
    xtsmonthly <- to.monthly(ts1)

    dts1 <- as.data.frame(xts1)
    colnames(dts1) <- c('Open', 'High', 'Low', 'Close')
    dts1$DateTime <- data.frame('DateTime' = index(xts1))

    dtswk <- as.data.frame(xtsweekly)
    colnames(dtswk) <- c('Open', 'High', 'Low', 'Close')
    dtswk$DateTime <- data.frame('DateTime' = index(xtsweekly))
    #process monthly 
    dtsmnth <- as.data.frame(xtsmonthly)
    colnames(dtsmnth) <- c('Open', 'High', 'Low', 'Close')
    dtsmnth$DateTime <- data.frame('DateTime' = index(xtsmonthly))
    write.zoo(xtsmonthly, paste(e$tradestationOutDir, "outmnth.txt", sep = '\\'), row.names = FALSE)
    
    
    

    myList <- list(dts1, dtswk)
    myenv$myList <- myList

} else {
    print('periodicity+++')

    xts1 <- as.xts(ts1)

    dts1 <- as.data.frame(xts1)
    colnames(dts1) <- c('Open', 'High', 'Low', 'Close')
    dts1$DateTime <- data.frame('DateTime' = index(xts1))
    myList <- list(dts1)
    myenv$myList <- myList

}
