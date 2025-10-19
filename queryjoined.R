#query joined 

library(quantmod)
library('stringr')
library('zoo')
library(dplyr)
e <- globalenv()
e.prod <- 1
if (e.prod) wd<-getwd()

myenv <- e
directory <- myenv$workDir


e$scriptDir <- paste(wd, "\\", sep = "")
source('envall.R', echo = FALSE)

if (!exists("foo", mode = "function")) source( 'myFUN.R', echo = FALSE)



sink(file = "out1.txt", append = FALSE,
     type = c("output", "message"), split = FALSE)
queryfile <- "conso-joined.csv"
print(paste(myenv$dataDir, queryfile, sep = ''))
querylist <- read.csv(file = paste(myenv$dataDir,queryfile, sep = ''))

print("Month Low list ")
dateToday <-"2021-12-14"
dfFilter <- filter(querylist, date ==dateToday , PCT <0.5)

#dfFilter <-filter(querylist,ProbRet.x <20)
nrow(dfFilter)
dfFilter$symbol1
print("Week Low test")
dfFilter <- filter(querylist, date ==dateToday)
dfFilter <- filter(dfFilter, DIn.y <0)
dfFilter$symbol1

