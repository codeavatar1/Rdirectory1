#TfIfffmer Json version run at 30 seconds sec second interval .
library('jsonlite')
library(quantmod)
library('stringr')
library('zoo')
library(dplyr)

sink('sinkxy.txt')
e <- globalenv()
e.prod <- 0
if (e.prod) setwd('C:\\Users\\bvh89\\Scripts\\')
wd <- getwd()
myenv <- e
directory <- myenv$workDir


e$scriptDir <- paste(wd, "\\", sep = "")
source(paste(e$scriptDir, 'envall.R', sep = ""), echo = FALSE)

if (!exists("foo", mode = "function")) source(paste(e$prodDir, 'myFUN.R', sep = ''), echo = FALSE)


dateExt <- str_c(Sys.Date())
timehrs <- as.numeric(8)

df <-as.data.frame(getQuote(Symbols="btc-usd", src="yahoo"))
colnames(df)
print(df[1,])
ticker <- "RELIANCE.BO"
getSymbols(ticker, src = "yahoo")
nrow(RELIANCE.BO)
sink()