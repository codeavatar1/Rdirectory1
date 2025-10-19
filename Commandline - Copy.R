#install.packages('quantmod')
#install.packages('dplyr')
library(quantmod)
library('stringr')
library('zoo')
library(dplyr)




sink('sinkxy.txt')
e <- globalenv()
e.prod <- 0
if (e.prod) setwd('C:\\Users\\bvh8924\\Scripts\\')
wd <- getwd()



e$scriptDir <- paste(wd, "\\", sep = "")
source(paste(e$scriptDir, 'envall.R', sep = ""), echo = FALSE)

if (!exists("foo", mode = "function")) source(paste(e$prodDir, 'myFUN.R', sep = ''), echo =FALSE )


tickers <- c( 'NET', 'SSO','^GSPC')

#getSymbols(tickers, src = 'yahoo', from = '2019-01-01')
#getSymbols(Symbols="^GSPC", src = 'yahoo', from = '1990-01-01')
gspcmnth <- to.monthly(GSPC)

dfGSPCMnth <- data.frame('date'=index(gspcmnth), coredata(gspcmnth))
print(nrow(GSPC))
print(.libPaths())
write.csv(dfGSPCMnth, file = paste(myenv$dataDir,"gspcmnth1990zoo.txt" , sep = ''), row.names = FALSE)


sink()