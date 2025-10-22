
e <-globalenv()
#e.prod <-0
if (!e.prod) wd <-getwd()
if (e.prod) wd <-"~/myprojects/directory1"

e$scriptDir <- paste(wd, "/", sep = "")

e$dirName <- e$scriptDir
e$prodDir <- e$scriptDir
#e$analyticsLog <- 'C:\\Users\\bvh8924\\eclipse-workspace\\apache-tomcat-9.0.24\\logs\\analytics.log'


#set working dir
e$workDir <- '~'
e$dataDir <- paste(wd, "/data/", sep ="")
e$datanoIndsDir <- paste(wd,"/datanoinds/", sep ="")
e$workingDir <- e$workDir
myenv <- e
myList <- list()
myenv$myList <- myList

#set working dir
myenv$workDir <- wd
myenv$processFile <- ""
myenv$processDir <- wd
myenv$trigDir <- wd
myenv$trigFile <- 'TriggerOut.txt'
print(myenv)

