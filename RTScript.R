                library('dplyr')
                        

library('stringr')
library('zoo')
library('xts')



e <- globalenv()
e.prod <- 1
if (e.prod) setwd('C:\\Users\\bvh8924\\Scripts\\')
wd <- getwd()



e$scriptDir <- paste(wd, "\\", sep = "")
source(paste(e$scriptDir, 'envall.R', sep = ""), echo = TRUE)

if (!exists("foo", mode = "function")) source(paste(e$scriptDir, 'myFUN.R', sep = ''), echo = TRUE)



applyKeyreversalSignals <- function(df, f2, intrvl) {
    dxts <- df
    colnames(dxts) <- c('Open', 'High', 'Low', 'Close')
    intrvl  <-as.character(intrvl)

    

    
    m <- getOHLC(dxts)
    dxts$Date <- rownames(dxts)
    rownames(dxts) <- seq(1:nrow(dxts))
    mkeyDn <- getkeyReversalDn(m)
    mkeyUp <- getkeyReversalUp(m)

    dfrow <- dplyr::filter(dfseeds, (Interval == intrvl & Type == "TR"))
    print("TR filter")
    lmn <- as.numeric(dfrow$sum1)
    lsd <- as.numeric(dfrow$sd1)

    
    mTRs <- getTRSeed(m, lmn, lsd)
    #mVols <- getVolsRT(m)
    dfrowpct <- dplyr::filter(dfseeds, (Interval == intrvl & Type =="PCHG"))
    lmn <- as.numeric(dfrowpct$sum1)
    lsd <- as.numeric(dfrowpct$sd1)
    mVols <- getVolSeed(m, dfrowpct$sum1, dfrowpct$sd1)
    mDIs <-getDIs(m)
    dxts <- cbind(dxts$Date, dxts[, c('Open', 'High', 'Low', 'Close')])
    dxts <- cbind(dxts, mDIs,mkeyDn, mkeyUp, mTRs, mVols)

    fname <- paste(e$tradestationOutDir, f2, sep = '')
    write.csv(dxts, file = fname)


    return(dxts)
}

##getSeeds
getSeeds1 <- function() {

    dfs1 <- read.csv(file = paste(e$scriptDir, "group2.txt", sep = ""))
    return (dfs1)


}


dirName <- e$dirName
workDir <- e$workDir
scriptDir <- e$scriptDir






f1 <- e$analyticsLog

dfseeds <- as.data.frame(getSeeds1())
nrow(dfseeds)
ds <- read.csv(file = f1)
nrow(ds)
#ds <- ds[-seq(2:3),]
nrow(ds)

colnames(ds)
ds1 <- ds
colnames(ds1) <- c('Date', 'High', 'Low', 'Close')
ds1$High2 <- substring(ds[, 2], 37)
#trimws(ds1$High2, which = c("both", "left", "right"), whitespace = "[ \t\r\n]")
ds1$High2 <- trimws(ds1$High2, which = c("both", "left", "right"))

ds1$High <- ds1$High2
ds2 <- ds1
ds2$High <- as.numeric(as.character(ds2[, 2]))
ds2$Low <- as.numeric(as.character(ds2[, 3]))
ds2$Close <- as.numeric(as.character(ds2[, 4]))
ds2 <-dplyr::mutate(ds2, Open = lag(Close, n =1L))





dsfinal <- ds2
#mcore <- as.matrix(ds2[2:4])
mcore <- as.matrix(ds2[c('Open', 'High', 'Low','Close' )])

colnames(dsfinal)

#write.csv(dsfinal, file = paste(e$tradestationOutDir, "finalds0.txt", sep = ""))
#write.csv(dsfinal, file = 'dsfinal.txt')
#xds <- xts(dsfinal, order.by = as.POSIXlt(dsfinal$Date, tz = "", format = "%Y-%m-%d %H:%M:%S"))
rowIndex1 <- as.POSIXlt(dsfinal$Date, tz = "", format = "%Y-%m-%d %H:%M:%S")
ts0 <- xts(mcore, order.by = rowIndex1)

#coredata(ts0)

ts1 <- to.minutes(ts0, k = 1)
ts5 <- to.minutes5(ts0)
ts10 <- to.minutes10(ts0)

ts25 <- to.minutes(ts0, k = 2.5)


dxts0 <- as.data.frame(as.xts(ts0))
dxts1 <- as.data.frame(as.xts(ts1))

retVal <- applyKeyreversalSignals(dxts1, "dxts1.txt", 1)
dxts1 <- as.data.frame(retVal)

dxts10 <- as.data.frame(as.xts(ts10))

retVal <- applyKeyreversalSignals(dxts10, "dxts10.txt", 10)
dxts10 <- as.data.frame(retVal)
dxts5 <- as.data.frame(as.xts(ts5))

retVal <- applyKeyreversalSignals(dxts5, "dxts5.txt", 5)
dxts5 <- as.data.frame(retVal)
dxts25 <- as.data.frame(as.xts(ts25))

retVal <- applyKeyreversalSignals(dxts25, "dxts25.txt", 2.5)
dxts25 <- as.data.frame(retVal)
write.csv(retVal, file = paste(e$tradestationOutDir, 'retval.txt', sep = ""))
dxts25 <- mutate(dxts25, Interval = "2.5 min")
dxts5 <- mutate(dxts5, Interval = "5 min")
dxts1 <- mutate(dxts1, Interval = "1 min")
dxts10 <- mutate(dxts10, Interval = "10 min")
dfmerged <- as.data.frame(rbind(dxts1, dxts25, dxts5, dxts10))
write.csv(dfmerged, file = paste(e$tradestationOutDir, 'dfmerged.txt', sep = ""))
dfmerged <- read.csv(file = paste(e$tradestationOutDir, 'dfmerged.txt', sep = ""))
nrow(dfmerged)
#dfFilter <- filter(dfmerged, as.numeric(mkeyDn) > 0.0 || as.numeric(mkeyUp) > 0.0)
dfFilter <- filter(dfmerged, as.numeric(mkeyDn) > 0.0)
dfFilter <- arrange(dfFilter, Open)
nrow(dfFilter)
write.csv(dfFilter, file = paste(e$tradestationOutDir,   "df-filterDn.txt", sep = ""))
dfFilter1 <- filter(dfmerged, as.numeric(mkeyUp) > 0)
dfFilter1 <- arrange(dfFilter1, Open)
#dfFilter <-rbind(dfFilter, dfFilter1)

write.csv(dfFilter1, file = paste(e$tradestationOutDir, "df-filterUp.txt", sep = ""))
write.csv(dxts0, file = paste(e$tradestationOutDir, "ts0out.txt", sep = ""))